# Reading and writing a Spelling (CONTEXT.md, Language). Both directions belong
# to one module because they are one rule read twice: what `print` may leave
# bare is exactly what `parse` accepts as a bare identifier.

import CharKind
import Cursor
import Escape
import Multiline
import Number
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

	# The multi-line quoted Spelling: every line of `s` carries `indent`, and so
	# does the closing `"""`, which is the indentation Multiline measures the
	# rest against. A caller picks this form; `print` never does.
	print_multiline : Str, Str -> Str
	print_multiline = |s, indent| {
		lines = List.map(s.split_on("\n"), |line| print_multiline_line(line, indent))
		"\"\"\"\n${Str.join_with(lines, "\n")}\n${indent}\"\"\""
	}
}

disallowed_keyword_identifiers : List(Str)
disallowed_keyword_identifiers = ["true", "false", "null", "inf", "-inf", "nan"]

# non-initial-characters, applied to the first scalar of a bare identifier. What
# opens as a number is never a name, in either direction: Number owns that
# grammar and this is the only thing Spelling asks it.
bare_identifier_start_ok : List(U8) -> Bool
bare_identifier_start_ok = |bytes| Number.begins(bytes) == No and Cursor.kind(bytes) == Ident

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
	decoded = Escape.rewrite(body, Escape.decoded)?
	Ok(Str.from_utf8_lossy(decoded))
}

# Reads a single-line quoted string's raw body up to the closing `"`, rejecting
# a literal unescaped newline, and returns the still-encoded body. Every escape
# is copied through as it was spelled; decoding happens once, in
# `decode_escapes`, after any dedent.
scan_quoted_body : List(U8) -> Cursor.Scan(List(U8))
scan_quoted_body = |bytes| {
	go : List(U8), List(U8) -> Cursor.Scan(List(U8))
	go = |acc, remaining| match remaining {
		['"', .. as more] => Ok({ value: acc, cursor: more })
		[] => Err(Refused(UnterminatedString))
		# An escape is read whole, so a literal newline inside a whitespace
		# escape's run does not reach the illegal-character branch below.
		['\\', ..] => {
			found = Escape.scan(remaining)?
			go(List.concat(acc, Escape.preserved(found.value)), found.cursor)
		}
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
# every other escape as it was spelled for `decode_escapes` to resolve later,
# per the spec's required order.
resolve_ws_escapes : List(U8) -> Refusal.Or(List(U8))
resolve_ws_escapes = |bytes| Escape.rewrite(
	bytes,
	|escape| match escape.meaning {
		Discarded => []
		Bytes(_) => escape.spelled
	},
)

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

parse_multiline_quoted : List(U8) -> Cursor.Scan(Str)
parse_multiline_quoted = |bytes| {
	opener = Cursor.next(List.drop_first(bytes, 3))
	if opener.kind != Nl {
		Err(Refused(MultilineNeedsNewlineAfterOpener))
	} else {
		found = find_closing_quotes(opener.cursor, 3)?
		resolved = resolve_ws_escapes(found.value)?
		dedented = Multiline.dedent(resolved)?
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
				dedented = Multiline.dedent(found.value)?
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

quote_string : Str -> Str
quote_string = |s| "\"${escape_body(s)}\""

escape_body : Str -> Str
escape_body = |s| {
	go : List(U8) -> Str
	go = |bytes| match bytes {
		[] => ""
		[b, .. as more] if b < 0x80 => "${Escape.print_byte(b)}${go(more)}"
		[_, ..] => {
			step = Cursor.next(bytes)
			if step.kind == Ident {
				"${Str.from_utf8_lossy(step.taken)}${go(step.cursor)}"
			} else {
				"${Escape.print_scalar(CharKind.decode_utf8(step.taken))}${go(step.cursor)}"
			}
		}
	}
	go(s.to_utf8())
}

# A space is the one character `escape_body` leaves as itself that Multiline
# would then take back: a line of nothing but spaces is blank, and a blank line
# dedents to nothing whatever it spelled. Escaping the first one keeps the line
# from being blank at all.
is_only_spaces : Str -> Bool
is_only_spaces = |line| {
	bytes = line.to_utf8()
	Bool.not(List.is_empty(bytes)) and Bool.not(List.any(bytes, |b| b != ' '))
}

print_multiline_line : Str, Str -> Str
print_multiline_line = |line, indent| if line == "" {
	""
} else if is_only_spaces(line) {
	rest = Str.from_utf8_lossy(List.drop_first(line.to_utf8(), 1))
	"${indent}${Escape.print_scalar(' '.to_u32())}${rest}"
} else {
	"${indent}${escape_body(line)}"
}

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

# Escapes decode inside a quoted string, and a whitespace escape spans a run.
# Which escapes exist is the Escape module's, and asserted there.
expect read("\"a\\nb\"") == Ok({ value: "a\nb", cursor: [] })
expect read("\"a\\   b\"") == Ok({ value: "ab", cursor: [] })

# An escaped `"` does not end the string, and a `\u{...}` swallowing the closing
# one leaves the escape unterminated rather than the string.
expect read("\"\\t\\r\\\\\\\"\\s\"") == Ok({ value: "\t\r\\\" ", cursor: [] })
expect read("\"\\u{41\"") == Err(Refused(UnterminatedUnicodeEscape))

# A refusal from one escape is the whole read's answer.
expect read("\"\\u{d800}\"") == Err(Refused(UnicodeEscapeNotAScalar))
expect read("\"abc") == Err(Refused(UnterminatedString))
expect read("\"a\nb\"") == Err(Refused(IllegalCharacterInString))

# A multi-line string's last line is the indentation every other line is
# measured against, and it is not part of the value.
expect
	read(
		\\"""
		\\  a
		\\  b
		\\  """
		,
	)
		== Ok({ value: "a\nb", cursor: [] })

expect
	read(
		\\"""
		\\  a
		\\
		\\  b
		\\  """
		,
	)
		== Ok({ value: "a\n\nb", cursor: [] })

expect
	read(
		\\"""x
		\\"""
		,
	)
		== Err(Refused(MultilineNeedsNewlineAfterOpener))

expect
	read(
		\\"""
		\\  a
		\\"""
		,
	)
		== Ok({ value: "  a", cursor: [] })

expect
	read(
		\\"""
		\\  a
		\\  x"""
		,
	)
		== Err(Refused(MultilineFinalLineNotBlank))

expect
	read(
		\\"""
		\\ a
		\\  """
		,
	)
		== Err(Refused(MultilineIndentationMismatch))

expect
	read(
		\\"""
		\\abc
		\\
		,
	)
		== Err(Refused(UnterminatedMultilineString))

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
expect
	read(
		\\#"""x
		\\"""#
		,
	)
		== Err(Refused(RawMultilineNeedsNewlineAfterOpener))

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

# The multi-line form writes what `dedent` reads back: the closer's indentation
# on every line, and nothing of it in the value.
expect
	Spelling.print_multiline("a\nb", "    ")
		==
		\\"""
		\\    a
		\\    b
		\\    """

expect
	Spelling.print_multiline("a\n\nb", "  ")
		==
		\\"""
		\\  a
		\\
		\\  b
		\\  """

expect
	Spelling.print_multiline("a\n", "")
		==
		\\"""
		\\a
		\\
		\\"""

# A line of only spaces is blank to `dedent`, so it is not written as one.
expect Spelling.print_multiline("a\n  ", "") == "\"\"\"\na\n\\u{20} \n\"\"\""

# A `"""` in the value does not close the string, and a trailing quote does not
# run into the closer.
expect Spelling.print_multiline("a\n\"\"\"", "") == "\"\"\"\na\n\\\"\\\"\\\"\n\"\"\""

# The pair as a round trip, which is the one rule the module reads twice.
round_trips : Str -> Bool
round_trips = |s| read(Spelling.print(s)) == Ok({ value: s, cursor: [] })

round_trips_multiline : Str -> Bool
round_trips_multiline = |s| read(Spelling.print_multiline(s, "    ")) == Ok({ value: s, cursor: [] })

expect round_trips_multiline("a\nb")
expect round_trips_multiline("a\n\nb")
expect round_trips_multiline("\na")
expect round_trips_multiline("a\n")
expect round_trips_multiline("\n")
expect round_trips_multiline("  a\n b  ")
expect round_trips_multiline("a\n  ")
expect round_trips_multiline("a\n\"\"\"b\n\\c")
expect round_trips_multiline("a\n\té\u(a0)")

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
