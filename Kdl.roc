# The KDL document model, and the two operations kdl-org's corpus judges a
# parser by: reading a source document, and printing one back as the canonical
# form that corpus records.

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
    }

    Prop : { key : Str, value : Value }

    Value : { ty : Annotation, body : Body }

    Body : [
        Text(Str),
        Integer(I128),
        Decimal(F64),
        Boolean(Bool),
        Null,
    ]

    parse : Str -> Try(Document, [Invalid(Str), ..])
    parse = |_source| Err(Invalid("kdl-roc parses nothing yet"))

    # Canonical KDL, as the corpus README defines it: no comments, quoted
    # strings only, properties alphabetical, four-space indents, numbers in
    # their simplest decimal form.
    print : Document -> Str
    print = |_document| ""
}
