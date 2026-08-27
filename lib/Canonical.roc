# The Canonical form (CONTEXT.md, Language) of a Document: every rule the
# Corpus judges a printed Document by, and nothing that reads one. It imports
# Kdl rather than the other way round, so a consumer that only parses never
# compiles this in.

import Kdl
import Spelling

Canonical :: [].{
	# An empty Document still prints as a single newline, per the Corpus
	# (`empty.kdl`, `just_space.kdl`, ...): "a newline after the last node"
	# holds even when there is no last node.
	print : Kdl.Document -> Str
	print = |document| if List.is_empty(document) {
		"\n"
	} else {
		Str.join_with(List.map(document, |n| print_node(n, 0)), "")
	}
}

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

strip_leading_zeros : Str -> Str
strip_leading_zeros = |digits| {
	go : List(U8) -> List(U8)
	go = |bytes| match bytes {
		['0', .. as more] if Bool.not(List.is_empty(more)) => go(more)
		_ => bytes
	}
	Str.from_utf8_lossy(go(digits.to_utf8()))
}

print_fraction : [NoFraction, Fraction(Str)] -> Str
print_fraction = |fraction| match fraction {
	NoFraction => ""
	Fraction(digits) => ".${digits}"
}

print_exponent : [NoExponent, Exponent({ sign : Kdl.Sign, digits : Str })] -> Str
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

print_decimal : Kdl.Decimal -> Str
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

print_body : Kdl.Body -> Str
print_body = |body| match body {
	Text(s) => Spelling.print(s)
	Integer(i) => i.to_str()
	Decimal(d) => print_decimal(d)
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

# ---------------------------------------------------------------
# What the Canonical form spells, against Documents built by hand: no parse
# runs here, so a rule cannot be satisfied by the reader and the printer
# agreeing on the same mistake.
# ---------------------------------------------------------------

untyped : Kdl.Body -> Kdl.Value
untyped = |body| { ty: Untyped, body: body }

plain : Str, List(Kdl.Value), List(Kdl.Prop) -> Kdl.Node
plain = |name, args, props| Kdl.Node.{ ty: Untyped, name: name, args: args, props: props, children: [] }

finite : Kdl.Sign, Str, [NoFraction, Fraction(Str)], [NoExponent, Exponent({ sign : Kdl.Sign, digits : Str })] -> Kdl.Body
finite = |sign, integer, fraction, exponent| Decimal(Finite({ sign: sign, integer: integer, fraction: fraction, exponent: exponent }))

# A Document with no Nodes is still a newline.
expect Canonical.print([]) == "\n"

# Props sort by key and the last spelling of a key wins.
expect Canonical.print([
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
	==
	"node a=2 b=3\n"

# Four spaces per depth, and the closing brace sits at the parent's depth.
expect Canonical.print([
		Kdl.Node.{
			ty: Untyped,
			name: "a",
			args: [],
			props: [],
			children: [Kdl.Node.{ ty: Untyped, name: "b", args: [], props: [], children: [plain("c", [], [])] }],
		},
	])
	==
	"a {\n    b {\n        c\n    }\n}\n"

# An exponent's sign is written both ways; a positive one has no spelling in
# any source text, so only a hand-built Document can ask for it.
expect Canonical.print([plain("node", [untyped(finite(Positive, "1", Fraction("5"), Exponent({ sign: Positive, digits: "10" })))], [])]) == "node 1.5E+10\n"
expect Canonical.print([plain("node", [untyped(finite(Negative, "1", NoFraction, Exponent({ sign: Negative, digits: "07" })))], [])]) == "node -1E-7\n"

# The keywords are Decimals that spell as themselves.
expect Canonical.print([plain("node", [untyped(Decimal(Infinite(Negative))), untyped(Decimal(NotANumber))], [])]) == "node #-inf #nan\n"
