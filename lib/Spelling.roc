# Reading and writing a Spelling (CONTEXT.md, Language). Both directions belong
# to one module because they are one rule read twice: what `print` may leave
# bare is exactly what `parse` accepts as a bare identifier.

import unicode.Scalar
import CharKind

Spelling :: [].{
	# Never a number or a keyword — those are a Value's Body, and only a Value
	# has one.
	parse : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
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

starts_with : List(U8), List(U8) -> Bool
starts_with = |bytes, prefix| List.len(bytes) >= List.len(prefix) and List.take_first(bytes, List.len(prefix)) == prefix

disallowed_keyword_identifiers : List(Str)
disallowed_keyword_identifiers = ["true", "false", "null", "inf", "-inf", "nan"]

# non-initial-characters, applied to the first scalar of a bare identifier.
bare_identifier_start_ok : List(U8) -> Bool
bare_identifier_start_ok = |bytes| match bytes {
	[b, ..] if CharKind.is_digit(b) => Bool.False
	[s, d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.False
	[s, '.', d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.False
	['.', d, ..] if CharKind.is_digit(d) => Bool.False
	_ => match CharKind.scan(bytes).kind {
		Ident => Bool.True
		_ => Bool.False
	}
}

parse_bare_identifier : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
parse_bare_identifier = |bytes| {
	if Bool.not(bare_identifier_start_ok(bytes)) {
		Err(Invalid("expected an identifier"))
	} else {
		go : List(U8), List(U8) -> { name : List(U8), rest : List(U8) }
		go = |acc, remaining| match CharKind.scan(remaining).kind {
			Ident => {
				len = CharKind.scan(remaining).len
				go(List.concat(acc, List.take_first(remaining, len)), List.drop_first(remaining, len))
			}
			_ => { name: acc, rest: remaining }
		}
		found = go([], bytes)
		name = Str.from_utf8_lossy(found.name)
		if List.any(disallowed_keyword_identifiers, |kw| kw == name) {
			Err(Invalid("'${name}' must be quoted, not a bare identifier"))
		} else {
			rest = CharKind.finish_token(found.rest)?
			Ok({ value: name, rest: rest })
		}
	}
}

# Decodes the escapes shared by quoted and multi-line strings, applied to a
# body that (for multi-line strings) has already had its whitespace escapes
# resolved and its indentation stripped.
decode_escapes : List(U8) -> Try(Str, [Invalid(Str), ..])
decode_escapes = |body| {
	go : List(U8), List(U8) -> Try(List(U8), [Invalid(Str), ..])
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
						_ => Err(Invalid("invalid unicode escape"))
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
		['\\', .. as more] =>
			match CharKind.scan(more).kind {
				Ws | Nl => go(acc, skip_ws_or_nl_run(more))
				_ => Err(Invalid("invalid escape sequence"))
			}
		[b, .. as more] => go(List.append(acc, b), more)
	}
	decoded = go([], body)?
	Ok(Str.from_utf8_lossy(decoded))
}

# bytes is the content after `\u{`; collects up to 6 hex digits then requires `}`.
take_hex_digits : List(U8), U64 -> Try({ digits : List(U8) }, [Invalid(Str), ..])
take_hex_digits = |bytes, count|
	if count > 6 {
		Err(Invalid("unicode escape has too many hex digits"))
	} else {
		match bytes {
			[b, .. as more] if CharKind.is_hex_digit(b) => {
				rest = take_hex_digits(more, count + 1)?
				Ok({ digits: List.prepend(rest.digits, b) })
			}
			['}', ..] => Ok({ digits: [] })
			_ => Err(Invalid("unterminated unicode escape"))
		}
	}

# Reads a single-line quoted string's raw body up to the closing `"`, rejecting
# a literal unescaped newline, and returns the still-encoded body. Whitespace
# escapes and other escapes are both just copied through untouched here;
# decoding happens once, in `decode_escapes`, after any dedent.
scan_quoted_body : List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
scan_quoted_body = |bytes| {
	go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	go = |acc, remaining| match remaining {
		['"', .. as more] => Ok({ body: acc, rest: more })
		[] => Err(Invalid("unterminated string"))
		['\\', 'u', '{', .. as more] => {
			hex = take_hex_digits(more, 0)?
			go(List.concat(List.concat(acc, ['\\', 'u', '{']), List.take_first(more, List.len(hex.digits) + 1)), List.drop_first(more, List.len(hex.digits) + 1))
		}
		# Escaped whitespace spans a run of one or more literal whitespace/newline
		# characters, not just the one right after the backslash — including
		# further literal newlines, which would otherwise be illegal in a
		# single-line string.
		['\\', .. as more] if is_ws_or_nl_start(more) => {
			run = take_ws_or_nl_run(more)
			go(List.concat(List.concat(acc, ['\\']), run.taken), run.rest)
		}
		['\\', b, .. as more] => go(List.concat(acc, ['\\', b]), more)
		[_, ..] => {
			info = CharKind.scan(remaining)
			if info.kind == Nl or info.kind == Bad {
				Err(Invalid("illegal character in a single-line string"))
			} else {
				go(List.concat(acc, List.take_first(remaining, info.len)), List.drop_first(remaining, info.len))
			}
		}
	}
	go([], bytes)
}

parse_single_line_quoted : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
parse_single_line_quoted = |bytes| {
	scanned = scan_quoted_body(List.drop_first(bytes, 1))?
	value = decode_escapes(scanned.body)?
	rest = CharKind.finish_token(scanned.rest)?
	Ok({ value: value, rest: rest })
}

# Removes whitespace escapes (`\` followed by one or more literal
# whitespace/newline characters) from a multi-line string's raw body, leaving
# every other escape untouched for `decode_escapes` to resolve later, per the
# spec's required order.
resolve_ws_escapes : List(U8) -> Try(List(U8), [Invalid(Str), ..])
resolve_ws_escapes = |bytes| {
	go : List(U8), List(U8) -> Try(List(U8), [Invalid(Str), ..])
	go = |acc, remaining| match remaining {
		[] => Ok(acc)
		['\\', .. as more] => {
			info = CharKind.scan(more)
			if info.kind == Ws or info.kind == Nl {
				go(acc, skip_ws_or_nl_run(more))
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

skip_ws_or_nl_run : List(U8) -> List(U8)
skip_ws_or_nl_run = |bytes| match CharKind.scan(bytes).kind {
	Ws | Nl => skip_ws_or_nl_run(List.drop_first(bytes, CharKind.scan(bytes).len))
	_ => bytes
}

is_ws_or_nl_start : List(U8) -> Bool
is_ws_or_nl_start = |bytes| match CharKind.scan(bytes).kind {
	Ws | Nl => Bool.True
	_ => Bool.False
}

take_ws_or_nl_run : List(U8) -> { taken : List(U8), rest : List(U8) }
take_ws_or_nl_run = |bytes| match CharKind.scan(bytes).kind {
	Ws | Nl => {
		len = CharKind.scan(bytes).len
		found = take_ws_or_nl_run(List.drop_first(bytes, len))
		{ taken: List.concat(List.take_first(bytes, len), found.taken), rest: found.rest }
	}
	_ => { taken: [], rest: bytes }
}

# The `}` closing a `\u{...}`. Its absence is refused here rather than left to
# `decode_escapes`: answering with the body's own length would have this pass
# copy the whole remainder through as if it were the escape's content.
find_brace : List(U8) -> Try(U64, [Invalid(Str), ..])
find_brace = |bytes| match bytes {
	['}', ..] => Ok(0)
	[_, .. as more] => Ok(1 + find_brace(more)?)
	[] => Err(Invalid("unterminated unicode escape"))
}

# Finds the first raw occurrence of a run of `quote_count` `"` bytes, not
# counting one that's backslash-escaped (`\"""`, escaping the delimiter itself,
# must not end the string early).
find_closing_quotes : List(U8), U64 -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
find_closing_quotes = |bytes, quote_count| {
	go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	go = |acc, remaining| match remaining {
		[] => Err(Invalid("unterminated multi-line string"))
		['\\', b, .. as more] => go(List.concat(acc, ['\\', b]), more)
		['"', ..] if starts_with(remaining, List.repeat('"', quote_count)) =>
			Ok({ body: acc, rest: List.drop_first(remaining, quote_count) })
		[b, .. as more] => go(List.append(acc, b), more)
	}
	go([], bytes)
}

# Whether every character in `bytes` is a (possibly multi-byte) whitespace
# scalar. Checking byte-by-byte would misclassify a continuation byte of
# something like NBSP or EM SPACE on its own.
is_all_ws : List(U8) -> Bool
is_all_ws = |bytes| match bytes {
	[] => Bool.True
	_ => match CharKind.scan(bytes).kind {
		Ws => is_all_ws(List.drop_first(bytes, CharKind.scan(bytes).len))
		_ => Bool.False
	}
}

# Checks a multi-line string's last line is whitespace only — that is the dedent
# prefix — and strips it from every other, non-blank line.
dedent_lines : List(U8) -> Try(List(U8), [Invalid(Str), ..])
dedent_lines = |resolved| {
	split = split_lines(resolved)
	if Bool.not(is_all_ws(split.last)) {
		Err(Invalid("multi-line string's final line must be whitespace only"))
	} else {
		stripped = List.map_try(split.content, |line| strip_prefix_line(line, split.last))?
		Ok(join_with_newline(stripped))
	}
}

strip_prefix_line : List(U8), List(U8) -> Try(List(U8), [Invalid(Str), ..])
strip_prefix_line = |line, prefix|
	if is_all_ws(line) {
		Ok([])
	} else if starts_with(line, prefix) {
		Ok(List.drop_first(line, List.len(prefix)))
	} else {
		Err(Invalid("multi-line string line does not match the closing indentation"))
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

parse_multiline_quoted : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
parse_multiline_quoted = |bytes| {
	after_open = List.drop_first(bytes, 3)
	if CharKind.scan(after_open).kind != Nl {
		Err(Invalid("a multi-line string must start with a newline after \"\"\""))
	} else {
		body_start = List.drop_first(after_open, CharKind.scan(after_open).len)
		found = find_closing_quotes(body_start, 3)?
		resolved = resolve_ws_escapes(found.body)?
		dedented = dedent_lines(resolved)?
		value = decode_escapes(dedented)?
		rest = CharKind.finish_token(found.rest)?
		Ok({ value: value, rest: rest })
	}
}

count_leading_hashes : List(U8) -> U64
count_leading_hashes = |bytes| match bytes {
	['#', .. as more] => 1 + count_leading_hashes(more)
	_ => 0
}

parse_raw_string : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
parse_raw_string = |bytes| {
	hashes = count_leading_hashes(bytes)
	after_hashes = List.drop_first(bytes, hashes)
	match after_hashes {
		['"', '"', '"', .. as more] => {
			after_open = more
			if CharKind.scan(after_open).kind != Nl {
				Err(Invalid("a multi-line raw string must start with a newline"))
			} else {
				body_start = List.drop_first(after_open, CharKind.scan(after_open).len)
				closer = List.concat(['"', '"', '"'], List.repeat('#', hashes))
				found = find_closing_raw(body_start, closer, Bool.True)?
				dedented = dedent_lines(found.body)?
				rest = CharKind.finish_token(found.rest)?
				Ok({ value: Str.from_utf8_lossy(dedented), rest: rest })
			}
		}
		['"', .. as more] => {
			closer = List.concat(['"'], List.repeat('#', hashes))
			found = find_closing_raw(more, closer, Bool.False)?
			rest = CharKind.finish_token(found.rest)?
			Ok({ value: Str.from_utf8_lossy(found.body), rest: rest })
		}
		_ => Err(Invalid("expected a raw string after #"))
	}
}

# `multiline` allows literal newlines in the body (the triple-quote form); a
# single-line raw string must not contain one.
find_closing_raw : List(U8), List(U8), Bool -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
find_closing_raw = |bytes, closer, multiline| {
	go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	go = |acc, remaining| match remaining {
		[] => Err(Invalid("unterminated raw string"))
		['"', ..] if starts_with(remaining, closer) => Ok({ body: acc, rest: List.drop_first(remaining, List.len(closer)) })
		[b, .. as more] =>
			if Bool.not(multiline) and CharKind.scan(remaining).kind == Nl {
				Err(Invalid("a single-line raw string cannot contain a literal newline"))
			} else {
				go(List.append(acc, b), more)
			}
		}
	go([], bytes)
}

consumes_as_identifier : List(U8) -> Bool
consumes_as_identifier = |bytes| match CharKind.scan(bytes).kind {
	Ident => {
		len = CharKind.scan(bytes).len
		rest = List.drop_first(bytes, len)
		List.is_empty(rest) or consumes_as_identifier(rest)
	}
	_ => Bool.False
}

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
			info = CharKind.scan(bytes)
			if info.kind == Ident {
				"${Str.from_utf8_lossy(List.take_first(bytes, info.len))}${go(List.drop_first(bytes, info.len))}"
			} else {
				"\\u{${to_hex(CharKind.decode_utf8(bytes, info.len))}}${go(List.drop_first(bytes, info.len))}"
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
