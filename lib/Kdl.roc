# The KDL document model, and the two operations kdl-org's corpus judges a
# parser by: reading a source document, and printing one back as the canonical
# form that corpus records.

import CharKind
import Cursor
import Spelling
import Number

Kdl :: [].{
	Document : List(Node)

	# `(name)` in front of a node or a value. Its own type because absent and
	# present-but-empty are different documents, and the second is refused.
	Annotation : [Untyped, Typed(Str)]

	# Nominal rather than an alias: a node holds its children, and a record
	# alias cannot mention itself.
	Node := {
		ty : Annotation,
		name : Str,
		args : List(Value),
		props : List(Prop),
		children : List(Node),
	}.{
		is_eq : _
	}

	Prop : { key : Str, value : Value }

	Value : { ty : Annotation, body : Body }

	# A decimal literal (a fraction and/or an exponent) is kept as the exact
	# canonical text the printer emits, not an F64: the corpus requires
	# `1.23E+1000` to round-trip, and no float type holds that magnitude.
	Body : [
		Text(Str),
		Integer(I128),
		Decimal(Str),
		Boolean(Bool),
		Null,
	]

	parse : Str -> Try(Document, [Invalid(Str), ..])
	parse = |source| {
		bytes = source.to_utf8()
		without_bom = match bytes {
			[0xef, 0xbb, 0xbf, .. as rest] => rest
			_ => bytes
		}
		found = parse_nodes(without_bom)?
		if List.is_empty(found.rest) {
			Ok(found.nodes)
		} else {
			Err(Invalid("unexpected trailing content"))
		}
	}

	# An empty document still canonicalizes to a single newline, per the corpus
	# (`empty.kdl`, `just_space.kdl`, ...): "a newline after the last node"
	# holds even when there is no last node.
	print : Document -> Str
	print = |document| if List.is_empty(document) {
		"\n"
	} else {
		Str.join_with(List.map(document, |n| print_node(n, 0)), "")
	}
}

# ---------------------------------------------------------------
# Whitespace, comments, and line continuations.
# ---------------------------------------------------------------

parse_multiline_comment : List(U8) -> Try(List(U8), [Invalid(Str), ..])
parse_multiline_comment = |bytes| {
	# bytes starts with "/*"; comments nest, so track a depth.
	go : List(U8), U64 -> Try(List(U8), [Invalid(Str), ..])
	go = |rest, depth| match rest {
		[] => Err(Invalid("unterminated block comment"))
		['*', '/', .. as more] => if depth == 1 {
			Ok(more)
		} else {
			go(more, depth - 1)
		}
		['/', '*', .. as more] => go(more, depth + 1)
		[_, .. as more] => go(more, depth)
	}
	go(List.drop_first(bytes, 2), 1)
}

# bytes starts with "//"; always succeeds, consuming through its own terminating
# newline (or eof), since that is part of the comment itself.
parse_single_line_comment : List(U8) -> List(U8)
parse_single_line_comment = |bytes| {
	go : List(U8) -> List(U8)
	go = |rest| match rest {
		[] => []
		['\r', '\n', .. as more] => more
		['\n', .. as more] | [0x0b, .. as more] | [0x0c, .. as more] | ['\r', .. as more] => more
		[_, .. as more] => go(more)
	}
	go(List.drop_first(bytes, 2))
}

# ws := unicode-space | multi-line-comment
skip_ws_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
skip_ws_star = |bytes| {
	after_ws = Cursor.skip_while(bytes, |k| k == Ws)
	match after_ws {
		['/', '*', ..] => {
			rest = parse_multiline_comment(after_ws)?
			skip_ws_star(rest)
		}
		_ => Ok(after_ws)
	}
}

# escline := '\' ws* (single-line-comment | newline | eof) ; bytes starts with '\'.
try_escline : List(U8) -> Try(List(U8), [Invalid(Str), ..])
try_escline = |bytes| {
	after_ws = skip_ws_star(List.drop_first(bytes, 1))?
	match after_ws {
		[] => Ok([])
		['/', '/', ..] => Ok(parse_single_line_comment(after_ws))
		_ => {
			step = Cursor.next(after_ws)
			match step.kind {
				Nl => Ok(step.cursor)
				_ => Err(Invalid("line continuation must end in a comment, newline, or eof"))
			}
		}
	}
}

# node-space := ws* escline ws* | ws+  (unrolled: any interleaving of ws units and esclines)
skip_node_space_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
skip_node_space_star = |bytes| {
	after_ws = Cursor.skip_while(bytes, |k| k == Ws)
	match after_ws {
		['/', '*', ..] => {
			rest = parse_multiline_comment(after_ws)?
			skip_node_space_star(rest)
		}
		['\\', ..] => {
			rest = try_escline(after_ws)?
			skip_node_space_star(rest)
		}
		_ => Ok(after_ws)
	}
}

# line-space := node-space | newline | single-line-comment
skip_line_space_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
skip_line_space_star = |bytes| {
	after_ws = Cursor.skip_while(bytes, |k| k == Ws or k == Nl)
	match after_ws {
		['/', '*', ..] => {
			rest = parse_multiline_comment(after_ws)?
			skip_line_space_star(rest)
		}
		['/', '/', ..] => skip_line_space_star(parse_single_line_comment(after_ws))
		['\\', ..] => {
			rest = try_escline(after_ws)?
			skip_line_space_star(rest)
		}
		_ => Ok(after_ws)
	}
}

at_node_end : List(U8) -> Bool
at_node_end = |bytes| match bytes {
	[] => Bool.True
	['/', '/', ..] => Bool.True
	[';', ..] => Bool.True
	['}', ..] => Bool.True
	_ => Cursor.kind(bytes) == Nl
}

consume_node_terminator : List(U8) -> Try(List(U8), [Invalid(Str), ..])
consume_node_terminator = |bytes| match bytes {
	[] => Ok([])
	['/', '/', ..] => Ok(parse_single_line_comment(bytes))
	[';', .. as rest] => Ok(rest)
	['}', ..] => Ok(bytes)
	_ => {
		step = Cursor.next(bytes)
		if step.kind == Nl {
			Ok(step.cursor)
		} else {
			Err(Invalid("expected a node terminator"))
		}
	}
}

# ---------------------------------------------------------------
# Values.
# ---------------------------------------------------------------

# bytes starts with '#': one of the six keywords, or a raw string, which opens
# with '#' too.
parse_hash_value : List(U8) -> Try({ body : Kdl.Body, rest : List(U8) }, [Invalid(Str), ..])
parse_hash_value = |bytes| match bytes {
	['#', 't', 'r', 'u', 'e', .. as more] => keyword_body(Boolean(Bool.True), more)
	['#', 'f', 'a', 'l', 's', 'e', .. as more] => keyword_body(Boolean(Bool.False), more)
	['#', 'n', 'u', 'l', 'l', .. as more] => keyword_body(Null, more)
	['#', 'i', 'n', 'f', .. as more] => keyword_body(Decimal("#inf"), more)
	['#', '-', 'i', 'n', 'f', .. as more] => keyword_body(Decimal("#-inf"), more)
	['#', 'n', 'a', 'n', .. as more] => keyword_body(Decimal("#nan"), more)
	_ => {
		raw = Spelling.parse(bytes)?
		Ok({ body: Text(raw.value), rest: raw.rest })
	}
}

keyword_body : Kdl.Body, List(U8) -> Try({ body : Kdl.Body, rest : List(U8) }, [Invalid(Str), ..])
keyword_body = |body, after| {
	rest = CharKind.finish_token(after)?
	Ok({ body: body, rest: rest })
}

parse_type_annotation : List(U8) -> Try({ ann : Kdl.Annotation, rest : List(U8) }, [Invalid(Str), ..])
parse_type_annotation = |bytes| match bytes {
	['(', .. as more] => {
		after_ws = skip_ws_star(more)?
		found = Spelling.parse(after_ws)?
		after_ws2 = skip_ws_star(found.rest)?
		match after_ws2 {
			[')', .. as rest] => Ok({ ann: Typed(found.value), rest: rest })
			_ => Err(Invalid("expected ) to close a type annotation"))
		}
	}
	_ => Ok({ ann: Untyped, rest: bytes })
}

parse_body : List(U8) -> Try({ body : Kdl.Body, rest : List(U8) }, [Invalid(Str), ..])
parse_body = |bytes| match bytes {
	['#', ..] => parse_hash_value(bytes)
	['"', ..] => {
		s = Spelling.parse(bytes)?
		Ok({ body: Text(s.value), rest: s.rest })
	}
	_ =>
		if Number.begins(bytes) {
			found = Number.parse(bytes)?
			Ok({ body: found.number, rest: found.rest })
		} else if Number.almost_begins(bytes) {
			Err(Invalid("a number needs an integer digit before the decimal point"))
		} else {
			s = Spelling.parse(bytes)?
			Ok({ body: Text(s.value), rest: s.rest })
		}
	}

parse_value : List(U8) -> Try({ value : Kdl.Value, rest : List(U8) }, [Invalid(Str), ..])
parse_value = |bytes| {
	ann = parse_type_annotation(bytes)?
	after_ws = skip_node_space_star(ann.rest)?
	found = parse_body(after_ws)?
	Ok({ value: { ty: ann.ann, body: found.body }, rest: found.rest })
}

# ---------------------------------------------------------------
# Nodes.
# ---------------------------------------------------------------

EntryKind : [ArgEntry(Kdl.Value), PropEntry(Kdl.Prop)]

parse_prop_or_arg : List(U8) -> Try({ kind : EntryKind, rest : List(U8) }, [Invalid(Str), ..])
parse_prop_or_arg = |bytes| {
	# A key is a string and nothing else, so an annotation, a keyword, a raw
	# string, or a number can only be an arg.
	must_be_arg = match bytes {
		['(', ..] | ['#', ..] => Bool.True
		_ => Number.begins(bytes)
	}
	if must_be_arg {
		v = parse_value(bytes)?
		Ok({ kind: ArgEntry(v.value), rest: v.rest })
	} else {
		key = Spelling.parse(bytes)?
		after_ws = skip_node_space_star(key.rest)?
		match after_ws {
			['=', .. as more] => {
				after_ws2 = skip_node_space_star(more)?
				v = parse_value(after_ws2)?
				Ok({ kind: PropEntry({ key: key.value, value: v.value }), rest: v.rest })
			}
			_ => Ok({ kind: ArgEntry({ ty: Untyped, body: Text(key.value) }), rest: key.rest })
		}
	}
}

NodeOutcome : [Kept(Kdl.Node), Discarded]

parse_base_node : List(U8) -> Try({ outcome : NodeOutcome, rest : List(U8) }, [Invalid(Str), ..])
parse_base_node = |bytes| {
	(slashdashed, start) = match bytes {
		['/', '-', .. as more] => (Bool.True, skip_line_space_star(more)?)
		_ => (Bool.False, bytes)
	}
	ann = parse_type_annotation(start)?
	after_ws = skip_node_space_star(ann.rest)?
	name = Spelling.parse(after_ws)?
	entries = parse_entries(name.rest, [], [])?
	found_children = parse_children_phase(entries.rest, [], Bool.False)?
	node = Node.{ ty: ann.ann, name: name.value, args: entries.args, props: entries.props, children: found_children.children }
	outcome = if slashdashed {
		Discarded
	} else {
		Kept(node)
	}
	Ok({ outcome: outcome, rest: found_children.rest })
}

# Entries (args and props, slashdash-commented or not) come first; a children
# block — any number of slashdashed ones around at most one real one — comes
# last. Once any children marker (real or slashdashed) has been seen, no further
# args or props are allowed: `foo123{bar}foo` is refused for exactly this reason.
parse_entries : List(U8), List(Kdl.Value), List(Kdl.Prop) -> Try({ args : List(Kdl.Value), props : List(Kdl.Prop), rest : List(U8) }, [Invalid(Str), ..])
parse_entries = |bytes, args, props| {
	after_space = skip_node_space_star(bytes)?
	match after_space {
		['{', ..] => Ok({ args: args, props: props, rest: after_space })
		['/', '-', .. as more] => {
			after_dash = skip_line_space_star(more)?
			match after_dash {
				['{', ..] => Ok({ args: args, props: props, rest: after_space })
				_ => {
					found = parse_prop_or_arg(after_dash)?
					parse_entries(found.rest, args, props)
				}
			}
		}
		_ =>
			if at_node_end(after_space) {
				Ok({ args: args, props: props, rest: after_space })
			} else {
				found = parse_prop_or_arg(after_space)?
				match found.kind {
					ArgEntry(v) => parse_entries(found.rest, List.append(args, v), props)
					PropEntry(p) => parse_entries(found.rest, args, List.append(props, p))
				}
			}
		}
}

parse_children_phase : List(U8), List(Kdl.Node), Bool -> Try({ children : List(Kdl.Node), rest : List(U8) }, [Invalid(Str), ..])
parse_children_phase = |bytes, children, has_real| {
	after_space = skip_node_space_star(bytes)?
	if at_node_end(after_space) {
		Ok({ children: children, rest: after_space })
	} else {
		match after_space {
			['/', '-', .. as more] => {
				after_dash = skip_line_space_star(more)?
				match after_dash {
					['{', ..] => {
						found = parse_children(after_dash)?
						parse_children_phase(found.rest, children, has_real)
					}
					_ => Err(Invalid("only a children block may follow a slashdash here"))
				}
			}
			['{', ..] =>
				if has_real {
					Err(Invalid("a node may have only one children block"))
				} else {
					found = parse_children(after_space)?
					parse_children_phase(found.rest, found.children, Bool.True)
				}
			_ => Err(Invalid("expected a children block or the end of the node"))
		}
	}
}

# bytes starts with '{'.
parse_children : List(U8) -> Try({ children : List(Kdl.Node), rest : List(U8) }, [Invalid(Str), ..])
parse_children = |bytes| {
	found = parse_nodes(List.drop_first(bytes, 1))?
	match found.rest {
		['}', .. as rest] => Ok({ children: found.nodes, rest: rest })
		_ => Err(Invalid("expected } to close a children block"))
	}
}

parse_nodes : List(U8) -> Try({ nodes : List(Kdl.Node), rest : List(U8) }, [Invalid(Str), ..])
parse_nodes = |bytes| {
	go : List(U8), List(Kdl.Node) -> Try({ nodes : List(Kdl.Node), rest : List(U8) }, [Invalid(Str), ..])
	go = |remaining, acc| {
		after_space = skip_line_space_star(remaining)?
		match after_space {
			[] | ['}', ..] => Ok({ nodes: acc, rest: after_space })
			_ => {
				found = parse_base_node(after_space)?
				after_terminator = consume_node_terminator(found.rest)?
				next_acc = match found.outcome {
					Kept(node) => List.append(acc, node)
					Discarded => acc
				}
				go(after_terminator, next_acc)
			}
		}
	}
	go(bytes, [])
}

# ---------------------------------------------------------------
# Printing: the corpus's canonical form.
# ---------------------------------------------------------------

compare_bytes : List(U8), List(U8) -> [LT, EQ, GT]
compare_bytes = |a, b| match (a, b) {
	([], []) => EQ
	([], _) => LT
	(_, []) => GT
	([x, .. as xs], [y, .. as ys]) => if x < y {
		LT
	} else if x > y {
		GT
	} else {
		compare_bytes(xs, ys)
	}
}

print_annotation : Kdl.Annotation -> Str
print_annotation = |ann| match ann {
	Untyped => ""
	Typed(s) => "(${Spelling.print(s)})"
}

print_body : Kdl.Body -> Str
print_body = |body| match body {
	Text(s) => Spelling.print(s)
	Integer(i) => i.to_str()
	Decimal(text) => text
	Boolean(Bool.True) => "#true"
	Boolean(Bool.False) => "#false"
	Null => "#null"
}

print_value : Kdl.Value -> Str
print_value = |v| "${print_annotation(v.ty)}${print_body(v.body)}"

dedupe_props : List(Kdl.Prop) -> List(Kdl.Prop)
dedupe_props = |props| List.fold(props, [], |acc, p| List.append(List.keep_if(acc, |e| e.key != p.key), p))

sorted_props : List(Kdl.Prop) -> List(Kdl.Prop)
sorted_props = |props| List.sort_with(dedupe_props(props), |a, b| compare_bytes(a.key.to_utf8(), b.key.to_utf8()))

indent_of : U64 -> Str
indent_of = |depth| if depth == 0 {
	""
} else {
	"    ${indent_of(depth - 1)}"
}

print_node : Kdl.Node, U64 -> Str
print_node = |node, depth| {
	indent = indent_of(depth)
	head_parts = List.concat(
		List.concat([Spelling.print(node.name)], List.map(node.args, print_value)),
		List.map(sorted_props(node.props), |p| "${Spelling.print(p.key)}=${print_value(p.value)}"),
	)
	head = "${indent}${print_annotation(node.ty)}${Str.join_with(head_parts, " ")}"
	if List.is_empty(node.children) {
		"${head}\n"
	} else {
		body = Str.join_with(List.map(node.children, |c| print_node(c, depth + 1)), "")
		"${head} {\n${body}${indent}}\n"
	}
}

# A `\u{...}` escape inside a multi-line string. No corpus case reaches this
# code: every recorded unicode escape sits in a single-line quoted string, which
# never passes through the multi-line string's whitespace-escape pass. These say
# what the corpus cannot.

# The escape's `}` is missing, so the brace scan has no answer to give.
expect match Kdl.parse("node \"\"\"\n\\u{41\n\"\"\"\n") {
	Err(Invalid(reason)) => reason == "unterminated unicode escape"
	Ok(_) => Bool.False
}

# A `\` between the braces. Resolving it as a whitespace escape would join the
# digits into `\u{41}` and decode `A`; the escape is one token and this is not
# a KDL document.
expect match Kdl.parse("node \"\"\"\n\\u{4\\\n1}\n\"\"\"\n") {
	Err(Invalid(reason)) => reason == "unterminated unicode escape"
	Ok(_) => Bool.False
}

# A well-formed one still decodes, so neither refusal above is the scan simply
# giving up on the whole branch.
expect match Kdl.parse("node \"\"\"\n\\u{41}\n\"\"\"\n") {
	Ok(document) => Kdl.print(document) == "node A\n"
	Err(_) => Bool.False
}

# ---------------------------------------------------------------
# What a Document is, rather than what it prints. The Canonical form sorts,
# dedupes, and drops what a Slashdash discarded, so a round-trip cannot tell a
# parse that got the shape right from one whose mistake the printer undoes.
# ---------------------------------------------------------------

untyped : Kdl.Body -> Kdl.Value
untyped = |body| { ty: Untyped, body: body }

plain : Str, List(Kdl.Value), List(Kdl.Prop) -> Kdl.Node
plain = |name, args, props| Node.{ ty: Untyped, name: name, args: args, props: props, children: [] }

# The Slashdash takes the Arg after it and nothing else, so the surviving Args
# are the first and the third. Printing shows two Args either way.
expect Kdl.parse("node 1 /-2 3\n") == Ok([plain("node", [untyped(Integer(1)), untyped(Integer(3))], [])])

# Source order, undeduped: canonicalization sorts by key and keeps the last of a
# repeated one, so `b=1 a=2 b=3` prints as `a=2 b=3` no matter which of the
# three the parser kept or in which order.
expect Kdl.parse("node b=1 a=2 b=3\n")
	==
	Ok([
		plain(
			"node",
			[],
			[
				{ key: "b", value: untyped(Integer(1)) },
				{ key: "a", value: untyped(Integer(2)) },
				{ key: "b", value: untyped(Integer(3)) },
			],
		),
	])

# A Node, an Arg, and a Prop's Value each carry their own Annotation; the one on
# `k=(d)2` belongs to the Value, never to the key.
expect Kdl.parse("(a)node (c)1 k=(d)2\n")
	==
	Ok([
		Node.{
			ty: Typed("a"),
			name: "node",
			args: [{ ty: Typed("c"), body: Integer(1) }],
			props: [{ key: "k", value: { ty: Typed("d"), body: Integer(2) } }],
			children: [],
		},
	])

# A Slashdashed children block is parsed and thrown away, so the Node keeps the
# real one — and a Node with an empty block has no children to distinguish it
# from a Node with no block at all.
expect Kdl.parse("node /-{ a } { b }\n") == Ok([Node.{ ty: Untyped, name: "node", args: [], props: [], children: [plain("b", [], [])] }])
expect Kdl.parse("node {}\n") == Ok([plain("node", [], [])])
