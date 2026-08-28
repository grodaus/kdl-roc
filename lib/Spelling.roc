# Reading and writing a Spelling (CONTEXT.md, Language). Both directions belong
# to one module because they are one rule read twice: what `print` may leave
# bare is exactly what `parse` accepts as a bare identifier.

import unicode.Scalar
import CharKind
import Cursor
import Refusal

Spelling :: [].{
	# Never a number or a keyword — those are a Value's Body, and only a Value
	# has one.
	parse : List(U8) -> Cursor.Scan(Str)
	parse = |bytes| match bytes {
		['"', '"', '"', ..] => parse_multiline_quoted(bytes)
		['"', ..] => parse_single_line_quoted(bytes)
		['#', ..] => parse_raw_string(bytes)
		_ => parse_bare_identifier(bytes)
	}

	# Bare if it round-trips as a bare identifier, quoted otherwise. The rule is
	# the same wherever a string is written.
	print : Str -> Str
	print = |s| if is_bare_printable(s) {
		s
	} else {
		quote_string(s)
	}
}

disallowed_keyword_identifiers : List(Str)
disallowed_keyword_identifiers = ["true", "false", "null", "inf", "-inf", "nan"]

# non-initial-characters, applied to the first scalar of a bare identifier.
bare_identifier_start_ok : List(U8) -> Bool
bare_identifier_start_ok = |bytes| match bytes {
	[b, ..] if CharKind.is_digit(b) => Bool.False
	[s, d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.False
	[s, '.', d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.False
	['.', d, ..] if CharKind.is_digit(d) => Bool.False
	_ => Cursor.kind(bytes) == Ident
}

parse_bare_identifier : List(U8) -> Cursor.Scan(Str)
parse_bare_identifier = |bytes| {
	if Bool.not(bare_identifier_start_ok(bytes)) {
		Err(Refused(IdentifierExpected))
	} else {
		found = Cursor.take_while(bytes, |k| k == Ident)
		name = Str.from_utf8_lossy(found.taken)
		if List.any(disallowed_keyword_identifiers, |kw| kw == name) {
			Err(Refused(KeywordMustBeQuoted(name)))
		} else {
			cursor = CharKind.finish_token(found.cursor)?
			Ok({ value: name, cursor: cursor })
		}
	}
}

# Decodes the escapes shared by quoted and multi-line strings, applied to a
# body that (for multi-line strings) has already had its whitespace escapes
# resolved and its indentation stripped.
decode_escapes : List(U8) -> Refusal.Or(Str)
decode_escapes = |body| {
	go : List(U8), List(U8) -> Refusal.Or(List(U8))
	go = |acc, remaining| match remaining {
		[] => Ok(acc)
		['\\', 'n', .. as more] => go(List.append(acc, '\n'), more)
		['\\', 'r', .. as more] => go(List.append(acc, '\r'), more)
		['\\', 't', .. as more] => go(List.append(acc, '\t'), more)
		['\\', '\\', .. as more] => go(List.append(acc, '\\'), more)
		['\\', '"', .. as more] => go(List.append(acc, '"'), more)
		['\\', 'b', .. as more] => go(List.append(acc, 0x08), more)
		['\\', 'f', .. as more] => go(List.append(acc, 0x0c), more)
		['\\', 's', .. as more] => go(List.append(acc, ' '), more)
		['\\', 'u', '{', .. as more] => {
			hex = take_hex_digits(more, 0)
			match hex {
				Ok(h) => {
					rest_after = List.drop_first(more, List.len(h.digits) + 1)
					# `take_hex_digits` caps at six digits, so the fold cannot
					# leave U32; `Scalar.from_u32` is what rejects a surrogate
					# or anything above U+10FFFF.
					cp = List.fold(h.digits, 0.U32, |acc2, d| acc2 * 16 + CharKind.hex_value(d))
					match Scalar.from_u32(cp) {
						Ok(scalar) if !List.is_empty(h.digits) =>
							go(List.concat(acc, Scalar.to_utf8(scalar)), rest_after)
						_ => Err(Refused(UnicodeEscapeNotAScalar))
					}
				}
				Err(e) => Err(e)
			}
		}
		# Escaped whitespace: `\` followed by one or more literal
		# whitespace/newline characters is discarded entirely. A multi-line
		# string's body already had this resolved (and dedented) before reaching
		# here; a single-line quoted string's has not, so it is handled in this
		# same pass.
		['\\', .. as more] => {
			run = Cursor.take_while(more, |k| k == Ws or k == Nl)
			if List.is_empty(run.taken) {
				Err(Refused(UnknownEscape))
			} else {
				go(acc, run.cursor)
			}
		}
		[b, .. as more] => go(List.append(acc, b), more)
	}
	decoded = go([], body)?
	Ok(Str.from_utf8_lossy(decoded))
}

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

# Reads a single-line quoted string's raw body up to the closing `"`, rejecting
# a literal unescaped newline, and returns the still-encoded body. Whitespace
# escapes and other escapes are both just copied through untouched here;
# decoding happens once, in `decode_escapes`, after any dedent.
scan_quoted_body : List(U8) -> Cursor.Scan(List(U8))
scan_quoted_body = |bytes| {
	go : List(U8), List(U8) -> Cursor.Scan(List(U8))
	go = |acc, remaining| match remaining {
		['"', .. as more] => Ok({ value: acc, cursor: more })
		[] => Err(Refused(UnterminatedString))
		['\\', 'u', '{', .. as more] => {
			hex = take_hex_digits(more, 0)?
			go(List.concat(List.concat(acc, ['\\', 'u', '{']), List.take_first(more, List.len(hex.digits) + 1)), List.drop_first(more, List.len(hex.digits) + 1))
		}
		# Escaped whitespace spans a run of one or more literal whitespace/newline
		# characters, not just the one right after the backslash — including
		# further literal newlines, which would otherwise be illegal in a
		# single-line string.
		['\\', .. as more] if is_ws_or_nl_start(more) => {
			run = Cursor.take_while(more, |k| k == Ws or k == Nl)
			go(List.concat(List.concat(acc, ['\\']), run.taken), run.cursor)
		}
		['\\', b, .. as more] => go(List.concat(acc, ['\\', b]), more)
		[_, ..] => {
			step = Cursor.next(remaining)
			if step.kind == Nl or step.kind == Bad {
				Err(Refused(IllegalCharacterInString))
			} else {
				go(List.concat(acc, step.taken), step.cursor)
			}
		}
	}
	go([], bytes)
}

parse_single_line_quoted : List(U8) -> Cursor.Scan(Str)
parse_single_line_quoted = |bytes| {
	scanned = scan_quoted_body(List.drop_first(bytes, 1))?
	value = decode_escapes(scanned.value)?
	cursor = CharKind.finish_token(scanned.cursor)?
	Ok({ value: value, cursor: cursor })
}

# Removes whitespace escapes (`\` followed by one or more literal
# whitespace/newline characters) from a multi-line string's raw body, leaving
# every other escape untouched for `decode_escapes` to resolve later, per the
# spec's required order.
resolve_ws_escapes : List(U8) -> Refusal.Or(List(U8))
resolve_ws_escapes = |bytes| {
	go : List(U8), List(U8) -> Refusal.Or(List(U8))
	go = |acc, remaining| match remaining {
		[] => Ok(acc)
		['\\', .. as more] => {
			run = Cursor.take_while(more, |k| k == Ws or k == Nl)
			if Bool.not(List.is_empty(run.taken)) {
				go(acc, run.cursor)
			} else {
				match more {
					# Copied through whole rather than byte by byte: a `\`
					# between the braces must not read as a whitespace escape,
					# which would let `\u{4\<newline>1}` decode as `A` instead
					# of earning the refusal it does.
					['u', '{', .. as after] => {
						end = find_brace(after)?
						go(List.concat(List.concat(acc, ['\\', 'u', '{']), List.take_first(after, end + 1)), List.drop_first(after, end + 1))
					}
					[b, .. as after] => go(List.concat(acc, ['\\', b]), after)
					[] => Ok(List.append(acc, '\\'))
				}
			}
		}
		[b, .. as more] => go(List.append(acc, b), more)
	}
	go([], bytes)
}

is_ws_or_nl_start : List(U8) -> Bool
is_ws_or_nl_start = |bytes| {
	k = Cursor.kind(bytes)
	k == Ws or k == Nl
}

# The `}` closing a `\u{...}`. Its absence is refused here rather than left to
# `decode_escapes`: answering with the body's own length would have this pass
# copy the whole remainder through as if it were the escape's content.
find_brace : List(U8) -> Refusal.Or(U64)
find_brace = |bytes| match bytes {
	['}', ..] => Ok(0)
	[_, .. as more] => Ok(1 + find_brace(more)?)
	[] => Err(Refused(UnterminatedUnicodeEscape))
}

# Finds the first raw occurrence of a run of `quote_count` `"` bytes, not
# counting one that's backslash-escaped (`\"""`, escaping the delimiter itself,
# must not end the string early).
find_closing_quotes : List(U8), U64 -> Cursor.Scan(List(U8))
find_closing_quotes = |bytes, quote_count| {
	go : List(U8), List(U8) -> Cursor.Scan(List(U8))
	go = |acc, remaining| match remaining {
		[] => Err(Refused(UnterminatedMultilineString))
		['\\', b, .. as more] => go(List.concat(acc, ['\\', b]), more)
		['"', ..] if Cursor.starts_with(remaining, List.repeat('"', quote_count)) =>
			Ok({ value: acc, cursor: List.drop_first(remaining, quote_count) })
		[b, .. as more] => go(List.append(acc, b), more)
	}
	go([], bytes)
}

# Whether every character in `bytes` is a (possibly multi-byte) whitespace
# scalar. Checking byte-by-byte would misclassify a continuation byte of
# something like NBSP or EM SPACE on its own.
is_all_ws : List(U8) -> Bool
is_all_ws = |bytes| List.is_empty(Cursor.skip_while(bytes, |k| k == Ws))

# Checks a multi-line string's last line is whitespace only — that is the dedent
# prefix — and strips it from every other, non-blank line.
dedent_lines : List(U8) -> Refusal.Or(List(U8))
dedent_lines = |resolved| {
	split = split_lines(resolved)
	if Bool.not(is_all_ws(split.last)) {
		Err(Refused(MultilineFinalLineNotBlank))
	} else {
		stripped = List.map_try(split.content, |line| strip_prefix_line(line, split.last))?
		Ok(join_with_newline(stripped))
	}
}

strip_prefix_line : List(U8), List(U8) -> Refusal.Or(List(U8))
strip_prefix_line = |line, prefix|
	if is_all_ws(line) {
		Ok([])
	} else if Cursor.starts_with(line, prefix) {
		Ok(List.drop_first(line, List.len(prefix)))
	} else {
		Err(Refused(MultilineIndentationMismatch))
	}

# Splitting on newlines always yields a last line, empty input included, so it
# is held apart from the rest: a multi-line string's closing indentation is that
# line, and there is no document in which it is absent.
split_lines : List(U8) -> { content : List(List(U8)), last : List(U8) }
split_lines = |bytes| {
	go : List(U8), List(U8), List(List(U8)) -> { content : List(List(U8)), last : List(U8) }
	go = |acc, remaining, lines| match remaining {
		[] => { content: lines, last: acc }
		['\n', .. as more] => go([], more, List.append(lines, acc))
		[b, .. as more] => go(List.append(acc, b), more, lines)
	}
	go([], bytes, [])
}

join_with_newline : List(List(U8)) -> List(U8)
join_with_newline = |lines| match lines {
	[] => []
	[only] => only
	[first, .. as rest] => List.concat(List.concat(first, ['\n']), join_with_newline(rest))
}

parse_multiline_quoted : List(U8) -> Cursor.Scan(Str)
parse_multiline_quoted = |bytes| {
	opener = Cursor.next(List.drop_first(bytes, 3))
	if opener.kind != Nl {
		Err(Refused(MultilineNeedsNewlineAfterOpener))
	} else {
		found = find_closing_quotes(opener.cursor, 3)?
		resolved = resolve_ws_escapes(found.value)?
		dedented = dedent_lines(resolved)?
		value = decode_escapes(dedented)?
		cursor = CharKind.finish_token(found.cursor)?
		Ok({ value: value, cursor: cursor })
	}
}

count_leading_hashes : List(U8) -> U64
count_leading_hashes = |bytes| match bytes {
	['#', .. as more] => 1 + count_leading_hashes(more)
	_ => 0
}

parse_raw_string : List(U8) -> Cursor.Scan(Str)
parse_raw_string = |bytes| {
	hashes = count_leading_hashes(bytes)
	after_hashes = List.drop_first(bytes, hashes)
	match after_hashes {
		['"', '"', '"', .. as more] => {
			opener = Cursor.next(more)
			if opener.kind != Nl {
				Err(Refused(RawMultilineNeedsNewlineAfterOpener))
			} else {
				closer = List.concat(['"', '"', '"'], List.repeat('#', hashes))
				found = find_closing_raw(opener.cursor, closer, Bool.True)?
				dedented = dedent_lines(found.value)?
				cursor = CharKind.finish_token(found.cursor)?
				Ok({ value: Str.from_utf8_lossy(dedented), cursor: cursor })
			}
		}
		['"', .. as more] => {
			closer = List.concat(['"'], List.repeat('#', hashes))
			found = find_closing_raw(more, closer, Bool.False)?
			cursor = CharKind.finish_token(found.cursor)?
			Ok({ value: Str.from_utf8_lossy(found.value), cursor: cursor })
		}
		_ => Err(Refused(RawStringExpectedAfterHash))
	}
}

# `multiline` allows literal newlines in the body (the triple-quote form); a
# single-line raw string must not contain one.
find_closing_raw : List(U8), List(U8), Bool -> Cursor.Scan(List(U8))
find_closing_raw = |bytes, closer, multiline| {
	go : List(U8), List(U8) -> Cursor.Scan(List(U8))
	go = |acc, remaining| match remaining {
		[] => Err(Refused(UnterminatedRawString))
		['"', ..] if Cursor.starts_with(remaining, closer) => Ok({ value: acc, cursor: List.drop_first(remaining, List.len(closer)) })
		[b, .. as more] =>
			if Bool.not(multiline) and Cursor.kind(remaining) == Nl {
				Err(Refused(NewlineInSingleLineRawString))
			} else {
				go(List.append(acc, b), more)
			}
		}
	go([], bytes)
}

consumes_as_identifier : List(U8) -> Bool
consumes_as_identifier = |bytes| List.is_empty(Cursor.skip_while(bytes, |k| k == Ident))

is_bare_printable : Str -> Bool
is_bare_printable = |s| {
	bytes = s.to_utf8()
	Bool.not(List.is_empty(bytes))
		and bare_identifier_start_ok(bytes)
			and consumes_as_identifier(bytes)
				and Bool.not(List.any(disallowed_keyword_identifiers, |kw| kw == s))
}

escape_byte_for_print : U8 -> Str
escape_byte_for_print = |b| match b {
	'\\' => "\\\\"
	'"' => "\\\""
	'\n' => "\\n"
	'\r' => "\\r"
	'\t' => "\\t"
	0x08 => "\\b"
	0x0c => "\\f"
	_ => Str.from_utf8_lossy([b])
}

quote_string : Str -> Str
quote_string = |s| {
	go : List(U8) -> Str
	go = |bytes| match bytes {
		[] => ""
		[b, .. as more] if b < 0x80 => "${escape_byte_for_print(b)}${go(more)}"
		[_, ..] => {
			step = Cursor.next(bytes)
			if step.kind == Ident {
				"${Str.from_utf8_lossy(step.taken)}${go(step.cursor)}"
			} else {
				"\\u{${to_hex(CharKind.decode_utf8(step.taken))}}${go(step.cursor)}"
			}
		}
	}
	"\"${go(s.to_utf8())}\""
}

to_hex : U32 -> Str
to_hex = |n| if n < 16 {
	hex_digit_str(n)
} else {
	"${to_hex(n // 16)}${to_hex(n % 16)}"
}

hex_digit_str : U32 -> Str
hex_digit_str = |n| match n {
	0 => "0"
	1 => "1"
	2 => "2"
	3 => "3"
	4 => "4"
	5 => "5"
	6 => "6"
	7 => "7"
	8 => "8"
	9 => "9"
	10 => "a"
	11 => "b"
	12 => "c"
	13 => "d"
	14 => "e"
	_ => "f"
}

# Splitting on newlines always yields a last line, and it is the closing
# indentation `dedent_lines` measures against. Empty input included.
expect split_lines([]) == { content: [], last: [] }
expect split_lines("a\n  ".to_utf8()) == { content: [['a']], last: [' ', ' '] }

read : Str -> Cursor.Scan(Str)
read = |source| Spelling.parse(source.to_utf8())

# A bare identifier, and the cursor left at whatever ended it.
expect read("foo") == Ok({ value: "foo", cursor: [] })
expect read("foo bar") == Ok({ value: "foo", cursor: [' ', 'b', 'a', 'r'] })
expect read("foo=1") == Ok({ value: "foo", cursor: ['=', '1'] })
expect read("é") == Ok({ value: "é", cursor: [] })

# Never a number and never a keyword: both are a Value's Body, so the spelling
# is refused here rather than read as a name.
expect read("1abc") == Err(Refused(IdentifierExpected))
expect read("-1") == Err(Refused(IdentifierExpected))
expect read(".5") == Err(Refused(IdentifierExpected))
expect read("true") == Err(Refused(KeywordMustBeQuoted("true")))
expect read("-inf") == Err(Refused(KeywordMustBeQuoted("-inf")))
expect read("\"true\"") == Ok({ value: "true", cursor: [] })

# A quoted string's escapes, including a whitespace escape spanning a run.
expect read("\"a\\nb\"") == Ok({ value: "a\nb", cursor: [] })
expect read("\"\\t\\r\\\\\\\"\\s\"") == Ok({ value: "\t\r\\\" ", cursor: [] })
expect read("\"a\\   b\"") == Ok({ value: "ab", cursor: [] })
expect read("\"\\u{41}\\u{1f600}\"") == Ok({ value: "A\u(1f600)", cursor: [] })

expect read("\"\\q\"") == Err(Refused(UnknownEscape))
expect read("\"\\u{d800}\"") == Err(Refused(UnicodeEscapeNotAScalar))
expect read("\"\\u{110000}\"") == Err(Refused(UnicodeEscapeNotAScalar))
expect read("\"\\u{1234567}\"") == Err(Refused(UnicodeEscapeTooLong))
expect read("\"\\u{41\"") == Err(Refused(UnterminatedUnicodeEscape))
expect read("\"abc") == Err(Refused(UnterminatedString))
expect read("\"a\nb\"") == Err(Refused(IllegalCharacterInString))

# A multi-line string's last line is the indentation every other line is
# measured against, and it is not part of the value.
expect read("\"\"\"\n  a\n  b\n  \"\"\"") == Ok({ value: "a\nb", cursor: [] })
expect read("\"\"\"\n  a\n\n  b\n  \"\"\"") == Ok({ value: "a\n\nb", cursor: [] })
expect read("\"\"\"x\n\"\"\"") == Err(Refused(MultilineNeedsNewlineAfterOpener))
expect read("\"\"\"\n  a\n\"\"\"") == Ok({ value: "  a", cursor: [] })
expect read("\"\"\"\n  a\n  x\"\"\"") == Err(Refused(MultilineFinalLineNotBlank))
expect read("\"\"\"\n a\n  \"\"\"") == Err(Refused(MultilineIndentationMismatch))
expect read("\"\"\"\nabc\n") == Err(Refused(UnterminatedMultilineString))

# A `\u{...}` inside a multi-line string, which is the one escape the
# whitespace-escape pass has to carry through whole. The corpus records no such
# case: every recorded unicode escape sits in a single-line quoted string.

# The escape's `}` is missing, so the brace scan has no answer to give.
expect read("\"\"\"\n\\u{41\n\"\"\"") == Err(Refused(UnterminatedUnicodeEscape))

# A `\` between the braces. Resolving it as a whitespace escape would join the
# digits into `\u{41}` and decode `A`; the escape is one token, and this is not
# a spelling.
expect read("\"\"\"\n\\u{4\\\n1}\n\"\"\"") == Err(Refused(UnterminatedUnicodeEscape))

# A well-formed one still decodes, so neither refusal above is the scan simply
# giving up on the whole branch.
expect read("\"\"\"\n\\u{41}\n\"\"\"") == Ok({ value: "A", cursor: [] })

# A raw string decodes nothing: a backslash is a backslash, and the hashes say
# where it ends.
expect read("#\"a\\nb\"#") == Ok({ value: "a\\nb", cursor: [] })
expect read("##\"a\"#b\"##") == Ok({ value: "a\"#b", cursor: [] })
expect read("#\"\"\"\n  a\\n\n  \"\"\"#") == Ok({ value: "a\\n", cursor: [] })
expect read("#\"a\nb\"#") == Err(Refused(NewlineInSingleLineRawString))
expect read("#\"abc") == Err(Refused(UnterminatedRawString))
expect read("#x") == Err(Refused(RawStringExpectedAfterHash))
expect read("#\"\"\"x\n\"\"\"#") == Err(Refused(RawMultilineNeedsNewlineAfterOpener))

# What `print` leaves bare is what `parse` reads back as a bare identifier;
# everything else is quoted, and a character no bare identifier may carry is
# written as an escape.
expect Spelling.print("foo") == "foo"
expect Spelling.print("é") == "é"
expect Spelling.print("true") == "\"true\""
expect Spelling.print("1") == "\"1\""
expect Spelling.print("a b") == "\"a b\""
expect Spelling.print("") == "\"\""
expect Spelling.print("a\nb\t\"\\") == "\"a\\nb\\t\\\"\\\\\""
expect Spelling.print("\u(a0)") == "\"\\u{a0}\""

# The pair as a round trip, which is the one rule the module reads twice.
round_trips : Str -> Bool
round_trips = |s| read(Spelling.print(s)) == Ok({ value: s, cursor: [] })

expect round_trips("foo")
expect round_trips("é")
expect round_trips("true")
expect round_trips("-1")
expect round_trips("")
expect round_trips("a b")
expect round_trips("a\nb")
expect round_trips("\u(a0)")
expect round_trips("\"\\")
expect round_trips("#\"")
