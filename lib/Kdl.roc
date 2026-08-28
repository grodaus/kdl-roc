# The KDL document model, and reading a source text into one. Printing a
# Document back is the Canonical form's, and lives in Canonical.roc.

import CharKind
import Cursor
import Refusal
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

	Sign : Number.Sign

	# A decimal literal is kept as its digits rather than an F64: the corpus
	# requires `1.23E+1000` to round-trip, and no float type holds that
	# magnitude.
	Decimal : Number.Decimal

	Body : [
		Text(Str),
		Integer(I128),
		Decimal(Decimal),
		Boolean(Bool),
		Null,
	]

	parse : Str -> Try(Document, [Refused(Refusal.Refusal), ..])
	parse = |source| {
		bytes = source.to_utf8()
		without_bom = match bytes {
			[0xef, 0xbb, 0xbf, .. as rest] => rest
			_ => bytes
		}
		# Rebuilding the tag is what widens `Refusal.Or`'s closed channel, and this
		# is the only signature that wants it open: a consumer composes their own
		# `?` against this one.
		found = Try.map_err(parse_nodes(without_bom), |Refused(refusal)| Refused(refusal))?
		if List.is_empty(found.cursor) {
			Ok(found.value)
		} else {
			Err(Refused(TrailingContent))
		}
	}
}

# ---------------------------------------------------------------
# Whitespace, comments, and line continuations.
# ---------------------------------------------------------------

parse_multiline_comment : List(U8) -> Refusal.Or(List(U8))
parse_multiline_comment = |bytes| {
	# bytes starts with "/*"; comments nest, so track a depth.
	go : List(U8), U64 -> Refusal.Or(List(U8))
	go = |rest, depth| match rest {
		[] => Err(Refused(UnterminatedBlockComment))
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
skip_ws_star : List(U8) -> Refusal.Or(List(U8))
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
try_escline : List(U8) -> Refusal.Or(List(U8))
try_escline = |bytes| {
	after_ws = skip_ws_star(List.drop_first(bytes, 1))?
	match after_ws {
		[] => Ok([])
		['/', '/', ..] => Ok(parse_single_line_comment(after_ws))
		_ => {
			step = Cursor.next(after_ws)
			match step.kind {
				Nl => Ok(step.cursor)
				_ => Err(Refused(EsclineNeedsLineEnd))
			}
		}
	}
}

# node-space := ws* escline ws* | ws+  (unrolled: any interleaving of ws units and esclines)
skip_node_space_star : List(U8) -> Refusal.Or(List(U8))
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
skip_line_space_star : List(U8) -> Refusal.Or(List(U8))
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

# Only ever called on bytes `at_node_end` has already accepted, and the five
# cases here are that same five: there is no terminator left to refuse.
consume_node_terminator : List(U8) -> Refusal.Or(List(U8))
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
			crash("a node ended on a character that is not a node terminator")
		}
	}
}

# ---------------------------------------------------------------
# Values.
# ---------------------------------------------------------------

# bytes starts with '#': one of the six keywords, or a raw string, which opens
# with '#' too.
parse_hash_value : List(U8) -> Cursor.Scan(Kdl.Body)
parse_hash_value = |bytes| match bytes {
	['#', 't', 'r', 'u', 'e', .. as more] => keyword_body(Boolean(Bool.True), more)
	['#', 'f', 'a', 'l', 's', 'e', .. as more] => keyword_body(Boolean(Bool.False), more)
	['#', 'n', 'u', 'l', 'l', .. as more] => keyword_body(Null, more)
	['#', 'i', 'n', 'f', .. as more] => keyword_body(Decimal(Infinite(Positive)), more)
	['#', '-', 'i', 'n', 'f', .. as more] => keyword_body(Decimal(Infinite(Negative)), more)
	['#', 'n', 'a', 'n', .. as more] => keyword_body(Decimal(NotANumber), more)
	_ => Cursor.map(Spelling.parse(bytes), |s| Text(s))
}

keyword_body : Kdl.Body, List(U8) -> Cursor.Scan(Kdl.Body)
keyword_body = |body, after| {
	cursor = CharKind.finish_token(after)?
	Ok({ value: body, cursor: cursor })
}

parse_type_annotation : List(U8) -> Cursor.Scan(Kdl.Annotation)
parse_type_annotation = |bytes| match bytes {
	['(', .. as more] => {
		after_ws = skip_ws_star(more)?
		found = Spelling.parse(after_ws)?
		after_ws2 = skip_ws_star(found.cursor)?
		match after_ws2 {
			[')', .. as rest] => Ok({ value: Typed(found.value), cursor: rest })
			_ => Err(Refused(UnclosedAnnotation))
		}
	}
	_ => Ok({ value: Untyped, cursor: bytes })
}

parse_body : List(U8) -> Cursor.Scan(Kdl.Body)
parse_body = |bytes| match bytes {
	['#', ..] => parse_hash_value(bytes)
	# A quoted string needs no case of its own: `begins` and `almost_begins`
	# both answer False on `"`, so it reaches the same Spelling below.
	_ =>
		if Number.begins(bytes) {
			Number.parse(bytes)
		} else if Number.almost_begins(bytes) {
			Err(Refused(NumberNeedsIntegerDigit))
		} else {
			Cursor.map(Spelling.parse(bytes), |s| Text(s))
		}
	}

parse_value : List(U8) -> Cursor.Scan(Kdl.Value)
parse_value = |bytes| {
	ann = parse_type_annotation(bytes)?
	after_ws = skip_node_space_star(ann.cursor)?
	found = parse_body(after_ws)?
	Ok({ value: { ty: ann.value, body: found.value }, cursor: found.cursor })
}

# ---------------------------------------------------------------
# Nodes.
# ---------------------------------------------------------------

EntryKind : [ArgEntry(Kdl.Value), PropEntry(Kdl.Prop)]

parse_prop_or_arg : List(U8) -> Cursor.Scan(EntryKind)
parse_prop_or_arg = |bytes| {
	# A key is a string and nothing else, so an annotation, a keyword, a raw
	# string, or a number can only be an arg.
	must_be_arg = match bytes {
		['(', ..] | ['#', ..] => Bool.True
		_ => Number.begins(bytes)
	}
	if must_be_arg {
		Cursor.map(parse_value(bytes), |v| ArgEntry(v))
	} else {
		key = Spelling.parse(bytes)?
		after_ws = skip_node_space_star(key.cursor)?
		match after_ws {
			['=', .. as more] => {
				after_ws2 = skip_node_space_star(more)?
				v = parse_value(after_ws2)?
				Ok({ value: PropEntry({ key: key.value, value: v.value }), cursor: v.cursor })
			}
			_ => Ok({ value: ArgEntry({ ty: Untyped, body: Text(key.value) }), cursor: key.cursor })
		}
	}
}

NodeOutcome : [Kept(Kdl.Node), Discarded]

parse_base_node : List(U8) -> Cursor.Scan(NodeOutcome)
parse_base_node = |bytes| {
	(slashdashed, start) = match bytes {
		['/', '-', .. as more] => (Bool.True, skip_line_space_star(more)?)
		_ => (Bool.False, bytes)
	}
	ann = parse_type_annotation(start)?
	after_ws = skip_node_space_star(ann.cursor)?
	name = Spelling.parse(after_ws)?
	entries = parse_entries(name.cursor, [], [])?
	found_children = parse_children_phase(entries.cursor, [], Bool.False)?
	node = Node.{ ty: ann.value, name: name.value, args: entries.value.args, props: entries.value.props, children: found_children.value }
	outcome = if slashdashed {
		Discarded
	} else {
		Kept(node)
	}
	Ok({ value: outcome, cursor: found_children.cursor })
}

# Entries (args and props, slashdash-commented or not) come first; a children
# block — any number of slashdashed ones around at most one real one — comes
# last. Once any children marker (real or slashdashed) has been seen, no further
# args or props are allowed: `foo123{bar}foo` is refused for exactly this reason.
parse_entries : List(U8), List(Kdl.Value), List(Kdl.Prop) -> Cursor.Scan({ args : List(Kdl.Value), props : List(Kdl.Prop) })
parse_entries = |bytes, args, props| {
	after_space = skip_node_space_star(bytes)?
	match after_space {
		['{', ..] => Ok({ value: { args: args, props: props }, cursor: after_space })
		['/', '-', .. as more] => {
			after_dash = skip_line_space_star(more)?
			match after_dash {
				['{', ..] => Ok({ value: { args: args, props: props }, cursor: after_space })
				_ => {
					found = parse_prop_or_arg(after_dash)?
					parse_entries(found.cursor, args, props)
				}
			}
		}
		_ =>
			if at_node_end(after_space) {
				Ok({ value: { args: args, props: props }, cursor: after_space })
			} else {
				found = parse_prop_or_arg(after_space)?
				match found.value {
					ArgEntry(v) => parse_entries(found.cursor, List.append(args, v), props)
					PropEntry(p) => parse_entries(found.cursor, args, List.append(props, p))
				}
			}
		}
}

parse_children_phase : List(U8), List(Kdl.Node), Bool -> Cursor.Scan(List(Kdl.Node))
parse_children_phase = |bytes, children, has_real| {
	after_space = skip_node_space_star(bytes)?
	if at_node_end(after_space) {
		Ok({ value: children, cursor: after_space })
	} else {
		match after_space {
			['/', '-', .. as more] => {
				after_dash = skip_line_space_star(more)?
				match after_dash {
					['{', ..] => {
						found = parse_children(after_dash)?
						parse_children_phase(found.cursor, children, has_real)
					}
					_ => Err(Refused(SlashdashNeedsChildrenBlock))
				}
			}
			['{', ..] =>
				if has_real {
					Err(Refused(SecondChildrenBlock))
				} else {
					found = parse_children(after_space)?
					parse_children_phase(found.cursor, found.value, Bool.True)
				}
			_ => Err(Refused(ChildrenBlockOrNodeEndExpected))
		}
	}
}

# bytes starts with '{'.
parse_children : List(U8) -> Cursor.Scan(List(Kdl.Node))
parse_children = |bytes| {
	found = parse_nodes(List.drop_first(bytes, 1))?
	match found.cursor {
		['}', .. as rest] => Ok({ value: found.value, cursor: rest })
		_ => Err(Refused(UnclosedChildrenBlock))
	}
}

parse_nodes : List(U8) -> Cursor.Scan(List(Kdl.Node))
parse_nodes = |bytes| {
	go : List(U8), List(Kdl.Node) -> Cursor.Scan(List(Kdl.Node))
	go = |remaining, acc| {
		after_space = skip_line_space_star(remaining)?
		match after_space {
			[] | ['}', ..] => Ok({ value: acc, cursor: after_space })
			_ => {
				found = parse_base_node(after_space)?
				after_terminator = consume_node_terminator(found.cursor)?
				next_acc = match found.value {
					Kept(node) => List.append(acc, node)
					Discarded => acc
				}
				go(after_terminator, next_acc)
			}
		}
	}
	go(bytes, [])
}

# A `\u{...}` escape inside a multi-line string. No corpus case reaches this
# code: every recorded unicode escape sits in a single-line quoted string, which
# never passes through the multi-line string's whitespace-escape pass. These say
# what the corpus cannot.

# The escape's `}` is missing, so the brace scan has no answer to give.
expect Kdl.parse("node \"\"\"\n\\u{41\n\"\"\"\n") == Err(Refused(UnterminatedUnicodeEscape))

# A `\` between the braces. Resolving it as a whitespace escape would join the
# digits into `\u{41}` and decode `A`; the escape is one token and this is not
# a KDL document.
expect Kdl.parse("node \"\"\"\n\\u{4\\\n1}\n\"\"\"\n") == Err(Refused(UnterminatedUnicodeEscape))

# A well-formed one still decodes, so neither refusal above is the scan simply
# giving up on the whole branch.
expect Kdl.parse("node \"\"\"\n\\u{41}\n\"\"\"\n") == Ok([plain("node", [untyped(Text("A"))], [])])

# ---------------------------------------------------------------
# The Refusals the corpus records no case for. Without these, a tag nothing
# produces reads the same as one nothing can produce.
# ---------------------------------------------------------------

expect Kdl.parse("node 1e\n") == Err(Refused(ExponentNeedsDigit))

# `.5` alone is read as a name and refused as one; only after `=` or an
# annotation is it read as a number, which is where the spelling is refused.
expect Kdl.parse("node k=.5\n") == Err(Refused(NumberNeedsIntegerDigit))

# No trailing newline in either: a newline inside a single-line string is
# refused for being a newline, before the string can run out.
expect Kdl.parse("node \"abc") == Err(Refused(UnterminatedString))
expect Kdl.parse("node #\"abc") == Err(Refused(UnterminatedRawString))

expect Kdl.parse("node \"\"\"\nabc\n") == Err(Refused(UnterminatedMultilineString))
expect Kdl.parse("node #x\n") == Err(Refused(RawStringExpectedAfterHash))
expect Kdl.parse("/* x\nnode\n") == Err(Refused(UnterminatedBlockComment))
expect Kdl.parse("node (a b)\n") == Err(Refused(UnclosedAnnotation))
expect Kdl.parse("node {} /-foo\n") == Err(Refused(SlashdashNeedsChildrenBlock))

# A `}` with no block open ends the node list, leaving text `parse` has no node
# to read it as.
expect Kdl.parse("node\n}\n") == Err(Refused(TrailingContent))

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
