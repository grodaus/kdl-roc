# Reading a source text into a Document. What a Document is belongs to
# Document.roc, and printing one back to Canonical.roc.

import CharKind
import Cursor
import Document
import Refusal
import Space
import Spelling
import Number

Kdl :: [].{

	## Read a source text as a Document, or refuse it. A leading byte order mark
	## is dropped; anything after the last node is `TrailingContent`.
	parse : Str -> Try(Document.Document, [Refused(Refusal.Refusal), ..])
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

NodeEnd : [NotEnded, Ended(List(U8))]

# `}` ends a node without being consumed: it closes the block around it, and the
# scanner reading that block is the one that moves past it.
scan_node_end : List(U8) -> NodeEnd
scan_node_end = |bytes| match bytes {
	[] => Ended([])
	['/', '/', ..] => Ended(Space.skip_line_comment(bytes))
	[';', .. as rest] => Ended(rest)
	['}', ..] => Ended(bytes)
	_ => {
		step = Cursor.next(bytes)
		if step.kind == Nl {
			Ended(step.cursor)
		} else {
			NotEnded
		}
	}
}

# ---------------------------------------------------------------
# Values.
# ---------------------------------------------------------------

# bytes starts with '#': one of the six keywords, or a raw string, which opens
# with '#' too.
parse_hash_value : List(U8) -> Cursor.Scan(Document.Body)
parse_hash_value = |bytes| match bytes {
	['#', 't', 'r', 'u', 'e', .. as more] => keyword_body(Boolean(Bool.True), more)
	['#', 'f', 'a', 'l', 's', 'e', .. as more] => keyword_body(Boolean(Bool.False), more)
	['#', 'n', 'u', 'l', 'l', .. as more] => keyword_body(Null, more)
	['#', 'i', 'n', 'f', .. as more] => keyword_body(Decimal(Infinite(Positive)), more)
	['#', '-', 'i', 'n', 'f', .. as more] => keyword_body(Decimal(Infinite(Negative)), more)
	['#', 'n', 'a', 'n', .. as more] => keyword_body(Decimal(NotANumber), more)
	_ => Cursor.map(Spelling.parse(bytes), |s| Text(s))
}

keyword_body : Document.Body, List(U8) -> Cursor.Scan(Document.Body)
keyword_body = |body, after| {
	cursor = CharKind.finish_token(after)?
	Ok({ value: body, cursor: cursor })
}

parse_type_annotation : List(U8) -> Cursor.Scan(Document.Annotation)
parse_type_annotation = |bytes| match bytes {
	['(', .. as more] => {
		after_ws = Space.skip(more, NodeSpace)?
		found = Spelling.parse(after_ws)?
		after_ws2 = Space.skip(found.cursor, NodeSpace)?
		match after_ws2 {
			[')', .. as rest] => Ok({ value: Typed(found.value), cursor: rest })
			_ => Err(Refused(UnclosedAnnotation))
		}
	}
	_ => Ok({ value: Untyped, cursor: bytes })
}

parse_body : List(U8) -> Cursor.Scan(Document.Body)
parse_body = |bytes| match bytes {
	['#', ..] => parse_hash_value(bytes)
	# A quoted string needs no case of its own: `begins` answers `No` on `"`, so
	# it reaches the same Spelling below.
	_ => match Number.begins(bytes) {
		Yes => Number.parse(bytes)
		MissingIntegerDigit => Err(Refused(NumberNeedsIntegerDigit))
		No => Cursor.map(Spelling.parse(bytes), |s| Text(s))
	}
}

parse_value : List(U8) -> Cursor.Scan(Document.Value)
parse_value = |bytes| {
	ann = parse_type_annotation(bytes)?
	after_ws = Space.skip(ann.cursor, NodeSpace)?
	found = parse_body(after_ws)?
	Ok({ value: { ty: ann.value, body: found.value }, cursor: found.cursor })
}

# ---------------------------------------------------------------
# Nodes.
# ---------------------------------------------------------------

# An Entry is the reader's alone: a Node holds its Args and Props apart, and
# this exists for the stretch in which the scanner has read a name and cannot
# yet say which of the two it has.
Entry : [Arg(Document.Value), Prop(Document.Prop)]

parse_entry : List(U8) -> Cursor.Scan(Entry)
parse_entry = |bytes| {
	# A key is a string and nothing else, so an annotation, a keyword, a raw
	# string, or a number can only be an arg.
	must_be_arg = match bytes {
		['(', ..] | ['#', ..] => Bool.True
		# `MissingIntegerDigit` is not one: `.5` is read as a name here and
		# refused as one, and only after `=` is it read as a number.
		_ => Number.begins(bytes) == Yes
	}
	if must_be_arg {
		Cursor.map(parse_value(bytes), |v| Arg(v))
	} else {
		key = Spelling.parse(bytes)?
		after_ws = Space.skip(key.cursor, NodeSpace)?
		match after_ws {
			['=', .. as more] => {
				after_ws2 = Space.skip(more, NodeSpace)?
				v = parse_value(after_ws2)?
				Ok({ value: Prop({ key: key.value, value: v.value }), cursor: v.cursor })
			}
			_ => Ok({ value: Arg({ ty: Untyped, body: Text(key.value) }), cursor: key.cursor })
		}
	}
}

NodeOutcome : [Kept(Document.Node), Discarded]

parse_base_node : List(U8) -> Cursor.Scan(NodeOutcome)
parse_base_node = |bytes| {
	(slashdashed, start) = match bytes {
		['/', '-', .. as more] => (Bool.True, Space.skip(more, LineSpace)?)
		_ => (Bool.False, bytes)
	}
	ann = parse_type_annotation(start)?
	after_ws = Space.skip(ann.cursor, NodeSpace)?
	name = Spelling.parse(after_ws)?
	tail = parse_tail(name.cursor, empty_tail)?
	node = Document.Node.{ ty: ann.value, name: name.value, args: tail.value.args, props: tail.value.props, children: tail.value.children }
	outcome = if slashdashed {
		Discarded
	} else {
		Kept(node)
	}
	Ok({ value: outcome, cursor: tail.cursor })
}

# Everything a Node holds after its name, and how much of it may still come.
Tail : { args : List(Document.Value), props : List(Document.Prop), children : List(Document.Node), phase : Phase }

# How far through its tail a Node is. The first children marker — a real block or
# a Slashdashed one — ends the Entries for good, which is why `foo123{bar}foo` is
# refused, and only one real block may follow.
Phase : [Entries, Children, ChildrenRead]

empty_tail : Tail
empty_tail = { args: [], props: [], children: [], phase: Entries }

# Whether the Entry that follows is the Node's or the Slashdash's. The two are
# read the same way and refused in the same places, and differ only in whether
# the Tail keeps what was read and what the refusal is called.
Keep : [Kept, Discarded]

entry_read : Tail, List(U8), Keep -> Cursor.Scan(Tail)
entry_read = |tail, bytes, keep| match tail.phase {
	Children | ChildrenRead => match keep {
		Kept => Err(Refused(ChildrenBlockOrNodeEndExpected))
		Discarded => Err(Refused(SlashdashNeedsChildrenBlock))
	}
	Entries => {
		found = parse_entry(bytes)?
		next = match keep {
			Discarded => tail
			Kept => match found.value {
				Arg(v) => { ..tail, args: List.append(tail.args, v) }
				Prop(p) => { ..tail, props: List.append(tail.props, p) }
			}
		}
		Ok({ value: next, cursor: found.cursor })
	}
}

# bytes starts with '{'. A second block is refused before it is read, so
# `node {} {` is a SecondChildrenBlock rather than an unclosed one.
children_read : Tail, List(U8) -> Cursor.Scan(Tail)
children_read = |tail, bytes| match tail.phase {
	ChildrenRead => Err(Refused(SecondChildrenBlock))
	Entries | Children => {
		found = parse_children(bytes)?
		Ok({ value: { ..tail, children: found.value, phase: ChildrenRead }, cursor: found.cursor })
	}
}

# bytes starts with '{'. Read and thrown away, so a real block may still follow
# it, but the Entries are over either way.
slashdash_children_read : Tail, List(U8) -> Cursor.Scan(Tail)
slashdash_children_read = |tail, bytes| {
	found = parse_children(bytes)?
	next = match tail.phase {
		Entries => Children
		Children => Children
		ChildrenRead => ChildrenRead
	}
	Ok({ value: { ..tail, phase: next }, cursor: found.cursor })
}

# Everything a Node holds after its name: Entries (Slashdashed or not) until the
# first children marker, then any number of Slashdashed blocks around at most one
# real one. Each item names itself at the cursor, and the Tail says whether it may
# come here.
parse_tail : List(U8), Tail -> Cursor.Scan(Tail)
parse_tail = |bytes, tail| {
	after_space = Space.skip(bytes, NodeSpace)?
	match scan_node_end(after_space) {
		Ended(_) => Ok({ value: tail, cursor: after_space })
		NotEnded => {
			read = match after_space {
				['{', ..] => children_read(tail, after_space)
				['/', '-', .. as more] => {
					after_dash = Space.skip(more, LineSpace)?
					match after_dash {
						['{', ..] => slashdash_children_read(tail, after_dash)
						_ => entry_read(tail, after_dash, Discarded)
					}
				}
				_ => entry_read(tail, after_space, Kept)
			}
			found = read?
			parse_tail(found.cursor, found.value)
		}
	}
}

# bytes starts with '{'.
parse_children : List(U8) -> Cursor.Scan(List(Document.Node))
parse_children = |bytes| {
	found = parse_nodes(List.drop_first(bytes, 1))?
	match found.cursor {
		['}', .. as rest] => Ok({ value: found.value, cursor: rest })
		_ => Err(Refused(UnclosedChildrenBlock))
	}
}

parse_nodes : List(U8) -> Cursor.Scan(List(Document.Node))
parse_nodes = |bytes| {
	go : List(U8), List(Document.Node) -> Cursor.Scan(List(Document.Node))
	go = |remaining, acc| {
		after_space = Space.skip(remaining, LineSpace)?
		match after_space {
			[] | ['}', ..] => Ok({ value: acc, cursor: after_space })
			_ => {
				found = parse_base_node(after_space)?
				next_acc = match found.value {
					Kept(node) => List.append(acc, node)
					Discarded => acc
				}
				match scan_node_end(found.cursor) {
					Ended(after_terminator) => go(after_terminator, next_acc)
					NotEnded => Err(Refused(ChildrenBlockOrNodeEndExpected))
				}
			}
		}
	}
	go(bytes, [])
}

# ---------------------------------------------------------------
# The Refusals this module owns and the corpus records no case for. A Spelling's
# or a Number's are expected in the module that answers with them.
# ---------------------------------------------------------------

expect Kdl.parse("node (a b)\n") == Err(Refused(UnclosedAnnotation))
expect Kdl.parse("node {} /-foo\n") == Err(Refused(SlashdashNeedsChildrenBlock))

# A `}` with no block open ends the node list, leaving text `parse` has no node
# to read it as.
expect Kdl.parse("node\n}\n") == Err(Refused(TrailingContent))

# ---------------------------------------------------------------
# An Entry and a Value on their own, started mid-document as every scanner may
# be: what was read, and where the cursor was left for the Tail that continues
# from it.
# ---------------------------------------------------------------

scan_value : Str -> Cursor.Scan(Document.Value)
scan_value = |source| parse_value(source.to_utf8())

scan_entry : Str -> Cursor.Scan(Entry)
scan_entry = |source| parse_entry(source.to_utf8())

expect scan_value("1 x") == Ok({ value: Document.value(Integer(1)), cursor: [' ', 'x'] })
expect scan_value("(a)1;") == Ok({ value: { ty: Typed("a"), body: Integer(1) }, cursor: [';'] })

# Node space stands between an Annotation and its Body, and inside the
# Annotation around its name, so an Escline may join lines in either place. A
# bare newline is not Node space, and leaves no Body for the Annotation.
expect scan_value("(a) 1") == Ok({ value: { ty: Typed("a"), body: Integer(1) }, cursor: [] })
expect scan_value("(\\\n a\\\n)\\\n1") == Ok({ value: { ty: Typed("a"), body: Integer(1) }, cursor: [] })
expect scan_value("(a)\n1") == Err(Refused(IdentifierExpected))

# An Annotation with no name is not an absent one.
expect scan_value("()1") == Err(Refused(IdentifierExpected))

# The six keywords are Bodies of their own, and a raw string opens with the same
# `#` they do.
expect scan_value("#true") == Ok({ value: Document.value(Boolean(Bool.True)), cursor: [] })
expect scan_value("#-inf") == Ok({ value: Document.value(Decimal(Infinite(Negative))), cursor: [] })
expect scan_value("##\"a\"##") == Ok({ value: Document.value(Text("a")), cursor: [] })
expect scan_value("#truex") == Err(Refused(UnexpectedCharacterAfterToken))

# `=` makes a Prop of the name before it, and Node space may sit on either side
# of it. Without one the name is an Arg, and the cursor is left where the name
# ended either way.
expect scan_entry("foo bar") == Ok({ value: Arg(Document.value(Text("foo"))), cursor: [' ', 'b', 'a', 'r'] })
expect scan_entry("k=1 x") == Ok({ value: Prop({ key: "k", value: Document.value(Integer(1)) }), cursor: [' ', 'x'] })
expect scan_entry("k = 1") == Ok({ value: Prop({ key: "k", value: Document.value(Integer(1)) }), cursor: [] })
expect scan_entry("\"a b\"=#null") == Ok({ value: Prop({ key: "a b", value: Document.value(Null) }), cursor: [] })

# `1=2` is the Arg `1` with the `=` left standing, for the Tail to refuse as the
# next Entry.
expect scan_entry("(a)1") == Ok({ value: Arg({ ty: Typed("a"), body: Integer(1) }), cursor: [] })
expect scan_entry("#true") == Ok({ value: Arg(Document.value(Boolean(Bool.True))), cursor: [] })
expect scan_entry("1=2") == Ok({ value: Arg(Document.value(Integer(1))), cursor: ['=', '2'] })

# `.5` is not a number `begins` claims, so it is read as a name here and refused
# as one; after `=` it is a Body, and refused as a number instead.
expect scan_entry(".5") == Err(Refused(IdentifierExpected))
expect scan_entry("k=.5") == Err(Refused(NumberNeedsIntegerDigit))

# ---------------------------------------------------------------
# What a Tail takes, as its transitions rather than as documents: what a Phase
# refuses needs no source text around it.
# ---------------------------------------------------------------

after_block : Tail
after_block = { ..empty_tail, phase: ChildrenRead }

expect entry_read(after_block, "a".to_utf8(), Kept) == Err(Refused(ChildrenBlockOrNodeEndExpected))
expect entry_read(after_block, "a".to_utf8(), Discarded) == Err(Refused(SlashdashNeedsChildrenBlock))
expect children_read(after_block, "{}".to_utf8()) == Err(Refused(SecondChildrenBlock))

expect entry_read(empty_tail, "1".to_utf8(), Kept) == Ok({ value: { ..empty_tail, args: [Document.value(Integer(1))] }, cursor: [] })
expect entry_read(empty_tail, "1".to_utf8(), Discarded) == Ok({ value: empty_tail, cursor: [] })

expect Cursor.map(slashdash_children_read(empty_tail, "{}".to_utf8()), |t| t.phase) == Ok({ value: Children, cursor: [] })
expect Cursor.map(children_read(empty_tail, "{}".to_utf8()), |t| t.phase) == Ok({ value: ChildrenRead, cursor: [] })

# ---------------------------------------------------------------
# What a Document is, rather than what it prints. The Canonical form sorts,
# dedupes, and drops what a Slashdash discarded, so a round-trip cannot tell a
# parse that got the shape right from one whose mistake the printer undoes.
# ---------------------------------------------------------------

# The Slashdash takes the Arg after it and nothing else, so the surviving Args
# are the first and the third. Printing shows two Args either way.
expect Kdl.parse("node 1 /-2 3\n") == Ok([Document.node("node", [Document.value(Integer(1)), Document.value(Integer(3))], [])])

# Source order, undeduped: canonicalization sorts by key and keeps the last of a
# repeated one, so `b=1 a=2 b=3` prints as `a=2 b=3` no matter which of the
# three the parser kept or in which order.
expect Kdl.parse("node b=1 a=2 b=3\n")
	==
	Ok([
		Document.node(
			"node",
			[],
			[
				{ key: "b", value: Document.value(Integer(1)) },
				{ key: "a", value: Document.value(Integer(2)) },
				{ key: "b", value: Document.value(Integer(3)) },
			],
		),
	])

# A Node, an Arg, and a Prop's Value each carry their own Annotation; the one on
# `k=(d)2` belongs to the Value, never to the key.
expect Kdl.parse("(a)node (c)1 k=(d)2\n")
	==
	Ok([
		Document.Node.{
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
expect Kdl.parse("node /-{ a } { b }\n") == Ok([Document.Node.{ ty: Untyped, name: "node", args: [], props: [], children: [Document.node("b", [], [])] }])
expect Kdl.parse("node {}\n") == Ok([Document.node("node", [], [])])

# An Annotation holds Node space around its name (spec grammar,
# `type := '(' node-space* string node-space* ')'`), so an Escline may join its
# two lines.
expect Kdl.parse("(\\\n  a\\\n)node\n") == Ok([Document.Node.{ ty: Typed("a"), name: "node", args: [], props: [], children: [] }])
