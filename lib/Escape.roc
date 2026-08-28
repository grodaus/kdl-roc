# Which escapes a quoted Spelling (CONTEXT.md, Language) has, in both
# directions. Its own module because one rule — what a `\` may spell, and that
# `\u{...}` is a single token rather than a `\u` beside some braces — is read
# three ways by three passes, and written back by the printer. A caller that
# scans one escape at a time can never disagree with another about where one
# ends.

import unicode.Scalar
import CharKind
import Cursor
import Refusal

Escape :: [].{
	# What an escape stands for. A whitespace escape stands for nothing at all:
	# `\` before a run of literal whitespace is discarded, which is why this is
	# not simply the bytes.
	Meaning : [Bytes(List(U8)), Discarded]

	# One escape: what it means, and the bytes that spelled it. A pass keeps
	# whichever half it is for.
	Escape : { meaning : Escape.Meaning, spelled : List(U8) }

	# Reads the escape at the cursor, which must stand on the `\`.
	scan : List(U8) -> Cursor.Scan(Escape.Escape)
	scan = |bytes| match bytes {
		['\\', 'n', .. as more] => one('n', ['\n'], more)
		['\\', 'r', .. as more] => one('r', ['\r'], more)
		['\\', 't', .. as more] => one('t', ['\t'], more)
		['\\', '\\', .. as more] => one('\\', ['\\'], more)
		['\\', '"', .. as more] => one('"', ['"'], more)
		['\\', 'b', .. as more] => one('b', [0x08], more)
		['\\', 'f', .. as more] => one('f', [0x0c], more)
		# `\s` spells a space; a space never prints back as `\s`. The two
		# directions are asymmetric on purpose, and this is the only escape it
		# happens to.
		['\\', 's', .. as more] => one('s', [' '], more)
		['\\', 'u', '{', .. as more] => {
			hex = take_hex_digits(more, 0)?
			body_len = List.len(hex.digits) + 1
			# `take_hex_digits` caps at six digits, so the fold cannot leave U32;
			# `Scalar.from_u32` is what rejects a surrogate or anything above
			# U+10FFFF.
			cp = List.fold(hex.digits, 0.U32, |acc, d| acc * 16 + CharKind.hex_value(d))
			match Scalar.from_u32(cp) {
				Ok(scalar) if !List.is_empty(hex.digits) =>
					Ok({
						value: {
							meaning: Bytes(Scalar.to_utf8(scalar)),
							spelled: List.concat(['\\', 'u', '{'], List.take_first(more, body_len)),
						},
						cursor: List.drop_first(more, body_len),
					})

				_ => Err(Refused(UnicodeEscapeNotAScalar))
			}
		}
		# A whitespace escape spans the whole run of literal whitespace after the
		# `\`, newlines included — in a single-line string that run is how a
		# literal newline gets in without being one.
		['\\', .. as more] => {
			run = Cursor.take_while(more, |k| k == Ws or k == Nl)
			if List.is_empty(run.taken) {
				Err(Refused(UnknownEscape))
			} else {
				Ok({
					value: { meaning: Discarded, spelled: List.concat(['\\'], run.taken) },
					cursor: run.cursor,
				})
			}
		}
		_ => Err(Refused(UnknownEscape))
	}

	# Walks a body, handing every escape to `keep` and copying everything else
	# through. The three read-side passes differ only in what `keep` answers:
	# what the escape means, the bytes that spelled it, or nothing.
	rewrite : List(U8), (Escape.Escape -> List(U8)) -> Refusal.Or(List(U8))
	rewrite = |body, keep| {
		go : List(U8), List(U8) -> Refusal.Or(List(U8))
		go = |acc, remaining| match remaining {
			[] => Ok(acc)
			['\\', ..] => {
				found = scan(remaining)?
				go(List.concat(acc, keep(found.value)), found.cursor)
			}
			[b, .. as more] => go(List.append(acc, b), more)
		}
		go([], body)
	}

	# What the escape stands for, for a pass that decodes.
	decoded : Escape.Escape -> List(U8)
	decoded = |escape| match escape.meaning {
		Bytes(bytes) => bytes
		Discarded => []
	}

	# The bytes that spelled it, for a pass that leaves the escape for a later
	# one to decode.
	preserved : Escape.Escape -> List(U8)
	preserved = |escape| escape.spelled

	# How one ASCII byte is written inside a quoted Spelling. Anything without an
	# escape of its own is itself: `\s` decodes to a space, and a space still
	# prints as a space.
	print_byte : U8 -> Str
	print_byte = |b| match b {
		'\\' => "\\\\"
		'"' => "\\\""
		'\n' => "\\n"
		'\r' => "\\r"
		'\t' => "\\t"
		0x08 => "\\b"
		0x0c => "\\f"
		_ => Str.from_utf8_lossy([b])
	}

	# The `\u{...}` for a scalar no quoted Spelling may carry bare.
	print_scalar : U32 -> Str
	print_scalar = |cp| "\\u{${to_hex(cp)}}"
}

one : U8, List(U8), List(U8) -> Cursor.Scan(Escape.Escape)
one = |spelling, bytes, cursor| Ok({
	value: { meaning: Bytes(bytes), spelled: ['\\', spelling] },
	cursor: cursor,
})

# bytes is the content after `\u{`; collects up to 6 hex digits then requires `}`.
take_hex_digits : List(U8), U64 -> Refusal.Or({ digits : List(U8) })
take_hex_digits = |bytes, count|
	if count > 6 {
		Err(Refused(UnicodeEscapeTooLong))
	} else {
		match bytes {
			[b, .. as more] if CharKind.is_hex_digit(b) => {
				rest = take_hex_digits(more, count + 1)?
				Ok({ digits: List.prepend(rest.digits, b) })
			}
			['}', ..] => Ok({ digits: [] })
			_ => Err(Refused(UnterminatedUnicodeEscape))
		}
	}

to_hex : U32 -> Str
to_hex = |n| if n < 16 {
	Str.from_utf8_lossy([hex_digit(n)])
} else {
	"${to_hex(n // 16)}${to_hex(n % 16)}"
}

# Only ever asked about the sixteen values `to_hex` divides its input into.
hex_digit : U32 -> U8
hex_digit = |n| if n < 10 {
	'0' + n.to_u8_wrap()
} else {
	'a' + (n - 10).to_u8_wrap()
}

# One escape at a time, which is the interface the passes share and the one a
# whole quoted string used to be the only way to reach.
expect Escape.scan("\\n rest".to_utf8()) == Ok({ value: { meaning: Bytes(['\n']), spelled: ['\\', 'n'] }, cursor: [' ', 'r', 'e', 's', 't'] })
expect Escape.scan("\\u{1f600}x".to_utf8()) == Ok({ value: { meaning: Bytes([0xf0, 0x9f, 0x98, 0x80]), spelled: "\\u{1f600}".to_utf8() }, cursor: ['x'] })

# The whitespace escape is the run, not the one character after the `\`, and it
# stands for nothing.
expect Escape.scan("\\  \n x".to_utf8()) == Ok({ value: { meaning: Discarded, spelled: ['\\', ' ', ' ', '\n', ' '] }, cursor: ['x'] })

# `\u{...}` is a single token: it is refused where it is written, not carried
# through as a `\u` and some other bytes.
expect Escape.scan("\\u{d800}".to_utf8()) == Err(Refused(UnicodeEscapeNotAScalar))
expect Escape.scan("\\u{110000}".to_utf8()) == Err(Refused(UnicodeEscapeNotAScalar))
expect Escape.scan("\\u{}".to_utf8()) == Err(Refused(UnicodeEscapeNotAScalar))
expect Escape.scan("\\u{1234567}".to_utf8()) == Err(Refused(UnicodeEscapeTooLong))
expect Escape.scan("\\u{41".to_utf8()) == Err(Refused(UnterminatedUnicodeEscape))
expect Escape.scan("\\u{4\\n1}".to_utf8()) == Err(Refused(UnterminatedUnicodeEscape))
expect Escape.scan("\\q".to_utf8()) == Err(Refused(UnknownEscape))
expect Escape.scan("\\".to_utf8()) == Err(Refused(UnknownEscape))

# The three passes are the same walk with three answers to keep.
expect Escape.rewrite("a\\nb\\ \tc".to_utf8(), Escape.decoded) == Ok("a\nbc".to_utf8())
expect Escape.rewrite("a\\nb\\ \tc".to_utf8(), Escape.preserved) == Ok("a\\nb\\ \tc".to_utf8())
expect Escape.rewrite(
	"a\\nb\\ \tc".to_utf8(),
	|e| if e.meaning == Discarded {
		[]
	} else {
		e.spelled
	},
) == Ok("a\\nbc".to_utf8())

expect Escape.print_byte('\t') == "\\t"
expect Escape.print_byte(' ') == " "
expect Escape.print_scalar(0xa0) == "\\u{a0}"
expect Escape.print_scalar(0x1f600) == "\\u{1f600}"
