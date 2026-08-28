# kdl-roc

The KDL document language as a pure Roc package: bytes in, a Document out, and a
Document back to bytes. Most terms here are the KDL spec's own words and are not
kdl-roc's to change; where the code shortens one (`arg` for the spec's
"argument"), the short form is the term and the spec's is noted. Document,
Canonical form, CharKind, Cursor, Escape, Multiline, Spelling, Number and
Refusal are terms below and also the modules that own them; a consumer imports
Kdl to read, Canonical to write, and Document for the model both of those speak
in.

## Language

**Document**:
Every Node a source text holds, in the order it holds them. What `parse`
answers with and what `print` accepts. Two Documents compare with `==` — Node
derives `is_eq` — so a test may assert the shape `parse` answered with instead of
its Canonical form. The Document module owns this and every type under it, and
reads no source text and spells none, so neither direction can change the model
by itself.
_Avoid_: tree, AST, root.

**Node**:
One name, the Entries given to it, and the Nodes nested under it.
_Avoid_: element, tag, entry (a distinct term below).

**Entry**:
One Arg or Prop given to a Node. The two are one term because the parser cannot
know which it has until it has read past the name, and the Kdl module is the
only one that holds an Entry: a Node keeps its Args and Props apart, so nothing
downstream of the reader has one.
_Avoid_: field, attribute, item.

**Arg**:
A positional Value on a Node. The spec's "argument".
_Avoid_: parameter, operand.

**Prop**:
A key and its Value. The spec's "property". Order is not meaning: two Props with
one key are one Prop, and the last one written wins.
_Avoid_: attribute, key-value pair, option.

**Value**:
An Annotation and a Body. Every Arg and every Prop carries exactly one.
_Avoid_: scalar, literal, datum.

**Body**:
Which of the five things a Value is — text, an integer, a decimal, a boolean, or
null. The part of a Value that is not its Annotation.
_Avoid_: payload, content, inner.

**Number**:
The spec's number, read straight into a Body: an exact Integer, or a Decimal.
_Avoid_: numeral (the name of a Roc builtin), float, literal.

**Decimal**:
A real number too large or too fractional for an Integer, held as its parts —
sign, integer digits, fraction digits, exponent — and never as an F64, because
the Corpus requires `1.23E+1000` to round-trip. The spec's `#inf`, `#-inf` and
`#nan` are Decimals too: they are keywords rather than numbers, so nothing
parses into their parts, but they fill the same Body.
_Avoid_: float, real, fixed-point.

**Annotation**:
The `(name)` a Node or Value may be preceded by. Absent and present-but-empty
are different Documents, so it is its own type rather than an optional Str.
_Avoid_: type (bare), tag, hint.

**Canonical form**:
The one spelling of a Document the Corpus records: Props sorted and deduped,
four spaces per depth, keywords as `#true`/`#false`/`#null`, an exponent's sign
always written, and a trailing newline even when there are no Nodes. Every one
of those rules lives in the Canonical module, which reads a Document and never
a source text.
_Avoid_: pretty-print, format, normalise, serialise.

**Pretty form**:
The Canonical form with one rule swapped: a Text Body holding a newline is
written as a Multiline, closing one level in from the Node that holds it,
instead of escaped onto one line. One level is the caller's Indent — so many
spaces or so many tabs, and nothing else is spellable, because an indentation
that is not whitespace would print a Document that is no longer one. The
Canonical form's own level stays four spaces, which is what the Corpus records.
A Node name, a Prop key and an Annotation are spelled as the Canonical form
spells them. The Corpus records no text for it, so
what judges it is that reading one back gives a Document with the same Canonical
form. It lives in the Canonical module, being that form and one exception to it.
_Avoid_: pretty-print, format.

**Spelling**:
Which of the four ways a Node name, a Prop key, an Annotation's content, or a
Text Body is written: bare, quoted, multi-line, raw. A spelling is not part of a
Document — reading one answers with a Str, and the Canonical form picks the
spelling back.
_Avoid_: string (the word names both this and the Text Body), quoting, syntax.

**Multiline**:
The two Spellings written across more than one line — the `"""` quoted form and
its raw `#"""` counterpart. Their last line is the indentation every other line
is measured against and is no part of the value, which is the one rule they
share and the whole of the Multiline module. Only the Pretty form writes one,
and it writes nothing that rule would take back: a line of only spaces is blank
to a dedent, so it is spelled with an escape instead.
_Avoid_: heredoc, block string, triple-quoted.

**Escape**:
A `\` and what it spells inside a quoted Spelling. What it means and the bytes
that spelled it are both part of it, because the three passes over a quoted body
keep different halves: one decodes, one carries the spelling forward, one drops
the whitespace escape. A raw string has none — a `\` there is a `\`.
_Avoid_: sequence, backslash, encoding.

**Refusal**:
One way a source text is not KDL, named by a tag of its own. A Refusal is an
answer — the Corpus records inputs whose only correct outcome is one. Every one
a scanner can give is enumerated in the Refusal module, which also owns the
sentence each reads as and the one spelling of the channel every signature in
the package answers through; a caller matches the tag and never the sentence.
_Avoid_: error, failure, invalid.

**Slashdash**:
The spec's `/-`, which discards the Entry, Node, or children block after it. The
discarded text is still parsed: it has to be well-formed to be thrown away.
_Avoid_: comment (that is `//` and `/* */`), skip, ignore.

**Escline**:
The spec's `\` followed by space and then a newline, joining two lines into one.
_Avoid_: continuation, line break, escape.

**Node space**, **Line space**:
The spec's two whitespace positions, owned by the Space module. Node space
separates a Node's parts and may hold an Escline but never a bare newline; Line
space separates Nodes and may hold both. One skipper reads either, so a caller
names the position it stands in rather than picking a function per position.

**Scalar**:
A Unicode code point that is not a surrogate, owned by roc-lang/unicode and not
by kdl-roc. The parser works in UTF-8 bytes everywhere else; a Scalar exists
only where KDL forces one, which is the `\u{...}` escape and the `\u{...}` the
printer emits for a character no bare identifier or quoted string may carry.
_Avoid_: char, character (that is a CharKind's subject), rune, code point (the
wider term, which includes the surrogates a Scalar excludes).

**CharKind**:
What one character is to the parser: structural, space, newline, disallowed,
identifier, or end of input. Bare identifiers are defined by exclusion, so
`Ident` is every character no other kind claims.
_Avoid_: token, class, category.

**Cursor**:
Where a scanner has got to, as the input from that character onward. Any suffix
is one, so a scanner can be started mid-document. What it owns is how far one
character advances: CharKind measures the sequence, a Cursor hands back the
position after it, and so no scanner does UTF-8 arithmetic. Dropping a prefix a
scanner has just matched byte for byte is not that, and it does it directly.
_Avoid_: offset, index, position, pointer.

**Scan**:
What every scanner answers with: the thing it read and the Cursor after it, or a
Refusal. One type, so a caller reads `value` and `cursor` whatever it called.
Declared beside Cursor, which is the half of it that moves.
_Avoid_: result, parse result, outcome, remainder, rest.

**Corpus**:
kdl-org/kdl's `tests/test_cases`, recorded verbatim into a Roc module by
`scripts/gen-corpus.nu`. Generated, never edited; the flake regenerates it and
refuses a copy that disagrees.
_Avoid_: fixtures, test data, golden files.

**Case**:
One Corpus entry: a name, an input, and either the Canonical form that input
must print back as, or a Refusal.
_Avoid_: test, example, sample.

## Relationships

- A **Document** holds zero or more **Nodes**; a **Node** holds zero or more
  **Nodes**.
- A **Node** has one name, an **Annotation**, and zero or more **Entries**.
- An **Entry** is an **Arg** or a **Prop**; either way it carries one **Value**.
- A **Value** is one **Annotation** and one **Body**.
- Parsing a source text answers with one **Document** or one **Refusal**.
- Printing a **Document** answers with its **Canonical form** or its **Pretty
  form** — either way printing cannot fail.
- Every **Case** judges one of those two: the **Canonical form** of a
  **Document**, or that a text earns a **Refusal**.

## Example dialogue

> **Dev:** A **Node** with two Props spelled the same key — is that a
> **Refusal**?
> **Domain expert:** No. The spec says the last one wins, so it is one **Prop**
> and the Document is fine. A **Refusal** is a text that is not KDL at all. Two
> Props with one key is KDL that says something twice.
