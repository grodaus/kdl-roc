# A Document (CONTEXT.md, Language) and everything it is made of. Its own module
# because reading one and writing one are separate modules that both need it:
# Canonical would otherwise compile in the parser to name a Node. Nothing here
# reads a source text or spells one, so a change to either direction cannot
# reach it.

import Number

Document :: [].{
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

	Fraction : Number.Fraction

	Exponent : Number.Exponent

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

	# A Value with no Annotation, which is every Value a source text writes
	# without a `(name)` before it.
	value : Body -> Value
	value = |body| { ty: Untyped, body: body }

	# A Node with no Annotation and no children, which is the shape a caller
	# assembling a Document by hand writes most of.
	node : Str, List(Value), List(Prop) -> Node
	node = |name, args, props| Node.{ ty: Untyped, name: name, args: args, props: props, children: [] }
}

# The two builders answer the same values their long forms do, so a test may
# reach for either.
expect Document.value(Integer(1)) == { ty: Untyped, body: Integer(1) }
expect Document.node("a", [], []) == Document.Node.{ ty: Untyped, name: "a", args: [], props: [], children: [] }
