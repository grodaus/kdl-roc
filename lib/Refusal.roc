# Every way a source text is not KDL (CONTEXT.md, Language), named. A scanner
# answers with one of these rather than a sentence, so a caller can match on
# what went wrong; `to_str` is for display and nothing branches on it.

Refusal :: [].{

	## Every way a source text is not KDL, named. Match the tag; `to_str` is for
	## display and nothing branches on it.
	Refusal : [
		# CharKind
		UnexpectedCharacterAfterToken,

		# Number
		RadixDigitExpected,
		FractionNeedsDigit,
		ExponentNeedsDigit,
		NumberNeedsIntegerDigit,

		# Spelling
		IdentifierExpected,
		KeywordMustBeQuoted(Str),
		UnicodeEscapeNotAScalar,
		UnicodeEscapeTooLong,
		UnterminatedUnicodeEscape,
		UnknownEscape,
		UnterminatedString,
		IllegalCharacterInString,
		UnterminatedMultilineString,
		MultilineNeedsNewlineAfterOpener,
		RawStringExpectedAfterHash,
		RawMultilineNeedsNewlineAfterOpener,
		UnterminatedRawString,
		NewlineInSingleLineRawString,

		# Multiline
		MultilineFinalLineNotBlank,
		MultilineIndentationMismatch,

		# Space
		UnterminatedBlockComment,
		EsclineNeedsLineEnd,

		# Kdl
		TrailingContent,
		UnclosedAnnotation,
		SlashdashNeedsChildrenBlock,
		SecondChildrenBlock,
		ChildrenBlockOrNodeEndExpected,
		UnclosedChildrenBlock,
	]

	## An `a`, unless the source text is not KDL. This is the only spelling of the
	## Refusal channel in the package: closed, so a scanner that could refuse some
	## other way has to widen this line rather than its own signature.
	Or(a) : Try(a, [Refused(Refusal.Refusal)])

	## The sentence a Refusal reads as, for showing a person.
	to_str : Refusal.Refusal -> Str
	to_str = |refusal| match refusal {
		UnexpectedCharacterAfterToken => "unexpected character after a token"
		RadixDigitExpected => "expected a digit"
		FractionNeedsDigit => "a fraction needs a digit after the decimal point"
		ExponentNeedsDigit => "expected exponent digits"
		NumberNeedsIntegerDigit => "a number needs an integer digit before the decimal point"
		IdentifierExpected => "expected an identifier"
		KeywordMustBeQuoted(name) => "'${name}' must be quoted, not a bare identifier"
		UnicodeEscapeNotAScalar => "a unicode escape names no scalar"
		UnicodeEscapeTooLong => "unicode escape has too many hex digits"
		UnterminatedUnicodeEscape => "unterminated unicode escape"
		UnknownEscape => "invalid escape sequence"
		UnterminatedString => "unterminated string"
		IllegalCharacterInString => "illegal character in a single-line string"
		UnterminatedMultilineString => "unterminated multi-line string"
		MultilineNeedsNewlineAfterOpener => "a multi-line string must start with a newline after \"\"\""
		MultilineFinalLineNotBlank => "multi-line string's final line must be whitespace only"
		MultilineIndentationMismatch => "multi-line string line does not match the closing indentation"
		RawStringExpectedAfterHash => "expected a raw string after #"
		RawMultilineNeedsNewlineAfterOpener => "a multi-line raw string must start with a newline"
		UnterminatedRawString => "unterminated raw string"
		NewlineInSingleLineRawString => "a single-line raw string cannot contain a literal newline"
		TrailingContent => "unexpected trailing content"
		UnterminatedBlockComment => "unterminated block comment"
		EsclineNeedsLineEnd => "line continuation must end in a comment, newline, or eof"
		UnclosedAnnotation => "expected ) to close a type annotation"
		SlashdashNeedsChildrenBlock => "only a children block may follow a slashdash here"
		SecondChildrenBlock => "a node may have only one children block"
		ChildrenBlockOrNodeEndExpected => "expected a children block or the end of the node"
		UnclosedChildrenBlock => "expected } to close a children block"
	}
}
