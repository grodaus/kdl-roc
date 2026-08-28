# A CharKind (CONTEXT.md, Language), and the byte-level questions every other
# module reads its input through. Structural bytes, ASCII whitespace/newlines
# and ASCII control bytes are single-byte checks; at 0x80 and above the sequence
# is measured and matched against the handful of code points the spec singles
# out by name. `scan` answers a byte length, and Cursor is the only caller that
# may read one: advancing past a character belongs there, not to a parser.

import Refusal

CharKind :: [].{
	Kind : [Struct(U8), Ws, Nl, Bad, Ident, Eof]

	# The next character in `bytes`, however many bytes it takes.
	scan : List(U8) -> { len : U64, kind : Kind }
	scan = |bytes| match bytes {
		[] => { len: 0, kind: Eof }
		['\r', '\n', ..] => { len: 2, kind: Nl }
		['\n', ..] | [0x0b, ..] | [0x0c, ..] | ['\r', ..] => { len: 1, kind: Nl }
		['\t', ..] | [' ', ..] => { len: 1, kind: Ws }
		[b, ..] if b <= 0x08 or (b >= 0x0e and b <= 0x1f) or b == 0x7f => { len: 1, kind: Bad }
		[b, ..] if is_structural_byte(b) => { len: 1, kind: Struct(b) }
		[b, ..] if b < 0x80 => { len: 1, kind: Ident }
		[b, ..] => {
			len = utf8_len(b)
			{ len: len, kind: multibyte_kind(List.take_first(bytes, len)) }
		}
	}

	# A value, number, or identifier token must be followed by a valid
	# separator: a node-space unit, a real newline, one of `;}`, a comment, an
	# escline, or eof. `{` is included too: node-space* before a children block
	# may be empty (`foo123{bar}` is a name then a children block, not one
	# token). `=` is included for the same reason a property key's string is a
	# token in its own right: `prop=val` has no space before the marker. `)`
	# closes a type annotation's content, which is a token too: `(type)`.
	finish_token : List(U8) -> Refusal.Or(List(U8))
	finish_token = |bytes| if valid_after_token(bytes) {
		Ok(bytes)
	} else {
		Err(Refused(UnexpectedCharacterAfterToken))
	}

	is_digit : U8 -> Bool
	is_digit = |b| b >= '0' and b <= '9'

	is_hex_digit : U8 -> Bool
	is_hex_digit = |b| is_digit(b) or (b >= 'a' and b <= 'f') or (b >= 'A' and b <= 'F')

	hex_value : U8 -> U32
	hex_value = |b|
		if is_digit(b) {
			(b - '0').to_u32()
		} else if b >= 'a' and b <= 'f' {
			(b - 'a').to_u32() + 10
		} else {
			(b - 'A').to_u32() + 10
		}

	# `bytes` is one character, as `scan` measured it, and Roc admits only valid
	# UTF-8 (langref `strings.md`, Low-Level), so the sequence is always
	# complete. A shorter one would be a compiler guarantee broken, not input
	# this parser can receive.
	decode_utf8 : List(U8) -> U32
	decode_utf8 = |bytes| match bytes {
		[b] => b.to_u32()
		[b0, b1] => (b0 - 0xc0).to_u32() * 64 + (b1 - 0x80).to_u32()
		[b0, b1, b2] => (b0 - 0xe0).to_u32() * 4096 + (b1 - 0x80).to_u32() * 64 + (b2 - 0x80).to_u32()
		[b0, b1, b2, b3] =>
			(b0 - 0xf0).to_u32() * 262144 + (b1 - 0x80).to_u32() * 4096 + (b2 - 0x80).to_u32() * 64 + (b3 - 0x80).to_u32()
		_ => crash ("a UTF-8 sequence shorter than its own lead byte announced")
	}
}

is_structural_byte : U8 -> Bool
is_structural_byte = |b| match b {
	'(' | ')' | '{' | '}' | '[' | ']' | '/' | '\\' | '"' | '#' | ';' | '=' => Bool.True
	_ => Bool.False
}

utf8_len : U8 -> U64
utf8_len = |lead|
	if U8.bitwise_and(lead, 0xe0) == 0xc0 {
		2
	} else if U8.bitwise_and(lead, 0xf0) == 0xe0 {
		3
	} else if U8.bitwise_and(lead, 0xf8) == 0xf0 {
		4
	} else {
		1
	}

# The multi-byte Unicode code points the spec calls out by name. Anything else
# at or above 0x80 is an ordinary identifier character.
multibyte_kind : List(U8) -> CharKind.Kind
multibyte_kind = |seq| match seq {
	[0xc2, 0xa0] => Ws
	[0xc2, 0x85] => Nl
	[0xe1, 0x9a, 0x80] => Ws
	[0xe2, 0x80, b] if b >= 0x80 and b <= 0x8a => Ws
	[0xe2, 0x80, 0xaf] => Ws
	[0xe2, 0x81, 0x9f] => Ws
	[0xe3, 0x80, 0x80] => Ws
	[0xe2, 0x80, 0xa8] => Nl
	[0xe2, 0x80, 0xa9] => Nl
	[0xe2, 0x80, 0x8e] => Bad
	[0xe2, 0x80, 0x8f] => Bad
	[0xe2, 0x80, b] if b >= 0xaa and b <= 0xae => Bad
	[0xe2, 0x81, b] if b >= 0xa6 and b <= 0xa9 => Bad
	[0xef, 0xbb, 0xbf] => Bad
	_ => Ident
}

valid_after_token : List(U8) -> Bool
valid_after_token = |bytes| match bytes {
	[] => Bool.True
	[';', ..] | ['}', ..] | ['{', ..] | ['=', ..] | [')', ..] => Bool.True
	['/', '/', ..] | ['/', '*', ..] | ['/', '-', ..] | ['\\', ..] => Bool.True
	_ => match CharKind.scan(bytes).kind {
		Ws | Nl => Bool.True
		_ => Bool.False
	}
}

# The single-byte kinds, including the two-byte `\r\n` that is one newline and
# the `\r` that is one on its own.
expect CharKind.scan([]) == { len: 0, kind: Eof }
expect CharKind.scan("\r\nx".to_utf8()) == { len: 2, kind: Nl }
expect CharKind.scan("\rx".to_utf8()) == { len: 1, kind: Nl }
expect CharKind.scan("\u(0b)".to_utf8()) == { len: 1, kind: Nl }
expect CharKind.scan("\tx".to_utf8()) == { len: 1, kind: Ws }
expect CharKind.scan("\u(00)".to_utf8()) == { len: 1, kind: Bad }
expect CharKind.scan("\u(7f)".to_utf8()) == { len: 1, kind: Bad }
expect CharKind.scan("(x".to_utf8()) == { len: 1, kind: Struct('(') }
expect CharKind.scan("a".to_utf8()) == { len: 1, kind: Ident }

# Every multi-byte whitespace and newline the spec names, at both ends of the
# ranges. A length is a byte count, so a three-byte character reports 3 and the
# caller never counts one itself.
expect CharKind.scan("\u(a0)".to_utf8()) == { len: 2, kind: Ws }
expect CharKind.scan("\u(85)".to_utf8()) == { len: 2, kind: Nl }
expect CharKind.scan("\u(1680)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(2000)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(200a)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(202f)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(205f)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(3000)".to_utf8()) == { len: 3, kind: Ws }
expect CharKind.scan("\u(2028)".to_utf8()) == { len: 3, kind: Nl }
expect CharKind.scan("\u(2029)".to_utf8()) == { len: 3, kind: Nl }

# The disallowed code points: the two directional marks, the embedding and
# isolate ranges at both ends, and the byte order mark.
expect CharKind.scan("\u(200e)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(200f)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(202a)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(202e)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(2066)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(2069)".to_utf8()) == { len: 3, kind: Bad }
expect CharKind.scan("\u(feff)".to_utf8()) == { len: 3, kind: Bad }

# Bare identifiers are what no other kind claims, at every sequence width. The
# neighbours of a named range are ordinary characters, not near misses.
expect CharKind.scan("\u(e9)".to_utf8()) == { len: 2, kind: Ident }
expect CharKind.scan("\u(200b)".to_utf8()) == { len: 3, kind: Ident }
expect CharKind.scan("\u(202)".to_utf8()) == { len: 2, kind: Ident }
expect CharKind.scan("\u(1f600)".to_utf8()) == { len: 4, kind: Ident }

# A token ends at a separator, at one of the structural bytes that may follow
# one with no space, or at eof — and nowhere else.
expect CharKind.finish_token([]) == Ok([])
expect CharKind.finish_token("=1".to_utf8()) == Ok(['=', '1'])
expect CharKind.finish_token("\u(a0)x".to_utf8()) == Ok([0xc2, 0xa0, 'x'])
expect CharKind.finish_token("//c".to_utf8()) == Ok(['/', '/', 'c'])
expect CharKind.finish_token("abc".to_utf8()) == Err(Refused(UnexpectedCharacterAfterToken))
expect CharKind.finish_token("\"x\"".to_utf8()) == Err(Refused(UnexpectedCharacterAfterToken))

# Hex digits read the same in either case, and `hex_value` is only ever asked
# about a byte `is_hex_digit` accepted.
expect CharKind.is_digit('0') and CharKind.is_digit('9')
expect Bool.not(CharKind.is_digit('a'))
expect CharKind.is_hex_digit('f') and CharKind.is_hex_digit('F')
expect Bool.not(CharKind.is_hex_digit('g'))
expect CharKind.hex_value('7') == 7
expect CharKind.hex_value('a') == 10
expect CharKind.hex_value('F') == 15

# The inverse of `scan` measuring a sequence: what it measured decodes back to
# the code point it spells, at every width.
expect CharKind.decode_utf8("a".to_utf8()) == 0x61
expect CharKind.decode_utf8("\u(a0)".to_utf8()) == 0xa0
expect CharKind.decode_utf8("\u(3000)".to_utf8()) == 0x3000
expect CharKind.decode_utf8("\u(1f600)".to_utf8()) == 0x1f600
