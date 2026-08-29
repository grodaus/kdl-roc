# A Document (CONTEXT.md, Language) and everything it is made of. Its own module
# because reading one and writing one are separate modules that both need it:
# Canonical would otherwise compile in the parser to name a Node. It imports
# nothing, so neither reading a source text nor spelling one can reach it.

Document :: [].{

	## Every node a source text holds, in the order it holds them.
	Document : List(Node)

	## `(name)` in front of a node or a value. Its own type because absent and
	## present-but-empty are different documents, and the second is refused.
	Annotation : [Untyped, Typed(Str)]

	## One name, the args and props given to it, and the nodes nested under it.
	##
	## Nominal rather than an alias: a node holds its children, and a record
	## alias cannot mention itself.
	Node := {
		ty : Annotation,
		name : Str,
		args : List(Value),
		props : List(Prop),
		children : List(Node),
	}.{
		is_eq : _
	}

	## A key and its value. Order is not meaning: two props with one key are one
	## prop, and the last one written wins.
	Prop : { key : Str, value : Value }

	## An annotation and a body. Every arg and every prop carries exactly one.
	Value : { ty : Annotation, body : Body }

	Sign : [Positive, Negative]

	Fraction : [NoFraction, Fraction(Str)]

	Exponent : [NoExponent, Exponent({ sign : Sign, digits : Str })]

	## The parts a finite Decimal is held as, named so that every signature
	## mentioning one spells it the same way.
	Parts : { sign : Sign, integer : Str, fraction : Fraction, exponent : Exponent }

	## A decimal literal is kept as its digits rather than an F64: the KDL test
	## suite requires `1.23E+1000` to round-trip, and no float type holds that
	## magnitude. `#inf`, `#-inf` and `#nan` are keywords rather than numbers, so
	## nothing parses into their parts, but they fill the same Body.
	Decimal : [Finite(Parts), Infinite(Sign), NotANumber]

	## Which of the five things a Value is. The part of a Value that is not its
	## Annotation.
	Body : [
		Text(Str),
		Integer(I128),
		Decimal(Decimal),
		Boolean(Bool),
		Null,
	]

	## A Value with no Annotation, which is every Value a source text writes
	## without a `(name)` before it.
	value : Body -> Value
	value = |body| { ty: Untyped, body: body }

	## A Node with no Annotation and no children, which is the shape a caller
	## assembling a Document by hand writes most of.
	node : Str, List(Value), List(Prop) -> Node
	node = |name, args, props| Node.{ ty: Untyped, name: name, args: args, props: props, children: [] }
}

# The two builders answer the same values their long forms do, so a test may
# reach for either.
expect Document.value(Integer(1)) == { ty: Untyped, body: Integer(1) }
expect Document.node("a", [], []) == Document.Node.{ ty: Untyped, name: "a", args: [], props: [], children: [] }
