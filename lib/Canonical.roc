# The Canonical form (CONTEXT.md, Language) of a Document: every rule the
# Corpus judges a printed Document by, and nothing that reads one. It reaches
# the model through Document and never through Kdl, so a consumer that only
# prints never compiles the parser in.

import Document
import Spelling

Canonical :: [].{

	## One level of indentation, as a count of one character. A caller cannot
	## spell anything but whitespace, so a printed Document cannot stop being one.
	Indent : [Spaces(U64), Tabs(U64)]

	## Print a Document in the one spelling the KDL test suite records: props
	## sorted and deduped, four spaces per depth, `#true`/`#false`/`#null`, an
	## exponent's sign always written, and a trailing newline. Cannot fail.
	##
	## An empty Document prints as a single newline: "a newline after the last
	## node" holds even when there is no last node.
	print : Document.Document -> Str
	print = |document| write(document, Spaces(4), |s, _indent| Spelling.print(s))

	## Every rule `print` follows, with two changes: a Text Body holding a
	## newline is written as a multi-line string rather than escaped onto one
	## line, and one level of depth is the Indent the caller asks for. A Node
	## name, a Prop key and an Annotation are spelled as `print` spells them.
	print_pretty : Document.Document, Canonical.Indent -> Str
	print_pretty = |document, indent| write(
		document,
		indent,
		|s, at| if List.contains(s.to_utf8(), '\n') {
			Spelling.print_multiline(s, at)
		} else {
			Spelling.print(s)
		},
	)
}

# How a Text Body is spelled, given the indentation a Multiline would close at.
# The one rule the two forms disagree on.
SpellText : Str, Str -> Str

write : Document.Document, Canonical.Indent, SpellText -> Str
write = |document, indent, text| if List.is_empty(document) {
	"\n"
} else {
	Str.join_with(List.map(document, |n| print_node(n, 0, indent, text)), "")
}

compare_bytes : List(U8), List(U8) -> [Before, Same, After]
compare_bytes = |a, b| match (a, b) {
	([], []) => Same
	([], _) => Before
	(_, []) => After
	([x, .. as xs], [y, .. as ys]) => if x < y {
		Before
	} else if x > y {
		After
	} else {
		compare_bytes(xs, ys)
	}
}

print_annotation : Document.Annotation -> Str
print_annotation = |ann| match ann {
	Untyped => ""
	Typed(s) => "(${Spelling.print(s)})"
}

strip_leading_zeros : Str -> Str
strip_leading_zeros = |digits| {
	go : List(U8) -> List(U8)
	go = |bytes| match bytes {
		['0', .. as more] if Bool.not(List.is_empty(more)) => go(more)
		_ => bytes
	}
	Str.from_utf8_lossy(go(digits.to_utf8()))
}

print_fraction : Document.Fraction -> Str
print_fraction = |fraction| match fraction {
	NoFraction => ""
	Fraction(digits) => ".${digits}"
}

print_exponent : Document.Exponent -> Str
print_exponent = |exponent| match exponent {
	NoExponent => ""
	# The exponent's sign is written even when the source omitted a `+`: the
	# Corpus prints `1e10` back as `1E+10`.
	Exponent(e) => {
		sign = match e.sign {
			Positive => "+"
			Negative => "-"
		}
		"E${sign}${strip_leading_zeros(e.digits)}"
	}
}

print_decimal : Document.Decimal -> Str
print_decimal = |decimal| match decimal {
	Infinite(Positive) => "#inf"
	Infinite(Negative) => "#-inf"
	NotANumber => "#nan"
	Finite(parts) => {
		sign = match parts.sign {
			Positive => ""
			Negative => "-"
		}
		"${sign}${strip_leading_zeros(parts.integer)}${print_fraction(parts.fraction)}${print_exponent(parts.exponent)}"
	}
}

print_body : Document.Body, Str, SpellText -> Str
print_body = |body, indent, text| match body {
	Text(s) => text(s, indent)
	Integer(i) => i.to_str()
	Decimal(d) => print_decimal(d)
	Boolean(Bool.True) => "#true"
	Boolean(Bool.False) => "#false"
	Null => "#null"
}

print_value : Document.Value, Str, SpellText -> Str
print_value = |v, indent, text| "${print_annotation(v.ty)}${print_body(v.body, indent, text)}"

dedupe_props : List(Document.Prop) -> List(Document.Prop)
dedupe_props = |props| List.fold(props, [], |acc, p| List.append(List.keep_if(acc, |e| e.key != p.key), p))

sorted_props : List(Document.Prop) -> List(Document.Prop)
sorted_props = |props| List.sort_with(dedupe_props(props), |a, b| compare_bytes(a.key.to_utf8(), b.key.to_utf8()))

indent_of : Canonical.Indent, U64 -> Str
indent_of = |indent, depth| {
	repeated = match indent {
		Spaces(n) => List.repeat(' ', n * depth)
		Tabs(n) => List.repeat('\t', n * depth)
	}
	Str.from_utf8_lossy(repeated)
}

print_node : Document.Node, U64, Canonical.Indent, SpellText -> Str
print_node = |node, depth, indent, text| {
	at = indent_of(indent, depth)
	# A Multiline inside this Node closes one level in, where a child would sit.
	inner = indent_of(indent, depth + 1)
	head_parts = List.concat(
		List.concat([Spelling.print(node.name)], List.map(node.args, |v| print_value(v, inner, text))),
		List.map(sorted_props(node.props), |p| "${Spelling.print(p.key)}=${print_value(p.value, inner, text)}"),
	)
	head = "${at}${print_annotation(node.ty)}${Str.join_with(head_parts, " ")}"
	if List.is_empty(node.children) {
		"${head}\n"
	} else {
		body = Str.join_with(List.map(node.children, |c| print_node(c, depth + 1, indent, text)), "")
		"${head} {\n${body}${at}}\n"
	}
}

# ---------------------------------------------------------------
# What the Canonical form spells, against Documents built by hand: no parse
# runs here, so a rule cannot be satisfied by the reader and the printer
# agreeing on the same mistake.
# ---------------------------------------------------------------

finite : Document.Sign, Str, Document.Fraction, Document.Exponent -> Document.Body
finite = |sign, integer, fraction, exponent| Decimal(Finite({ sign: sign, integer: integer, fraction: fraction, exponent: exponent }))

# A Document with no Nodes is still a newline.
expect Canonical.print([]) == "\n"

# Props sort by key and the last spelling of a key wins.
expect Canonical.print([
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
	==
	"node a=2 b=3\n"

# Four spaces per depth, and the closing brace sits at the parent's depth.
expect Canonical.print([
	Document.Node.{
		ty: Untyped,
		name: "a",
		args: [],
		props: [],
		children: [Document.Node.{ ty: Untyped, name: "b", args: [], props: [], children: [Document.node("c", [], [])] }],
	},
])
	==
	\\a {
	\\    b {
	\\        c
	\\    }
	\\}
	\\

# An exponent's sign is written both ways; a positive one has no spelling in
# any source text, so only a hand-built Document can ask for it.
expect Canonical.print([Document.node("node", [Document.value(finite(Positive, "1", Fraction("5"), Exponent({ sign: Positive, digits: "10" })))], [])]) == "node 1.5E+10\n"
expect Canonical.print([Document.node("node", [Document.value(finite(Negative, "1", NoFraction, Exponent({ sign: Negative, digits: "07" })))], [])]) == "node -1E-7\n"

# The keywords are Decimals that spell as themselves.
expect Canonical.print([Document.node("node", [Document.value(Decimal(Infinite(Negative))), Document.value(Decimal(NotANumber))], [])]) == "node #-inf #nan\n"

# The Pretty form differs from the Canonical form only where a Text Body holds a
# newline: everything else the Corpus judges is the same text.
expect Canonical.print_pretty([], Spaces(4)) == "\n"
expect Canonical.print([Document.node("node", [Document.value(Text("a\nb"))], [])]) == "node \"a\\nb\"\n"
expect
	Canonical.print_pretty([Document.node("node", [Document.value(Text("a\nb"))], [])], Spaces(4))
		==
		\\node """
		\\    a
		\\    b
		\\    """
		\\
expect Canonical.print_pretty([Document.node("node", [Document.value(Text("ab"))], [])], Spaces(4)) == "node ab\n"

# A Prop's Value gets it too, and a Node one level in closes at that level.
nested_text : Document.Document
nested_text = [
	Document.Node.{
		ty: Untyped,
		name: "a",
		args: [],
		props: [],
		children: [Document.node("b", [], [{ key: "k", value: Document.value(Text("x\ny")) }])],
	},
]

expect
	Canonical.print_pretty(nested_text, Spaces(4))
		==
		\\a {
		\\    b k="""
		\\        x
		\\        y
		\\        """
		\\}
		\\

# The indentation the caller asks for is both the nesting and what a Multiline
# closes at, so the two cannot drift apart.
expect
	Canonical.print_pretty(nested_text, Spaces(2))
		==
		\\a {
		\\  b k="""
		\\    x
		\\    y
		\\    """
		\\}
		\\
expect Canonical.print_pretty(nested_text, Tabs(1)) == "a {\n\tb k=\"\"\"\n\t\tx\n\t\ty\n\t\t\"\"\"\n}\n"
expect
	Canonical.print_pretty(nested_text, Spaces(0))
		==
		\\a {
		\\b k="""
		\\x
		\\y
		\\"""
		\\}
		\\

# A Node name with a newline stays quoted: only a Text Body picks the Multiline.
expect Canonical.print_pretty([Document.node("a\nb", [], [])], Spaces(4)) == "\"a\\nb\"\n"
