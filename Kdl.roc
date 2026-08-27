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

	# A decimal literal (a fraction and/or an exponent) is kept as the exact
	# canonical text the printer emits, not an F64: the corpus requires
	# `1.23E+1000` to round-trip, and no float type holds that magnitude.
	Body : [
		Text(Str),
		Integer(I128),
		Decimal(Str),
		Boolean(Bool),
		Null,
	]

	# ---------------------------------------------------------------
	# Byte classification. Structural bytes, ASCII whitespace/newlines, and
	# ASCII control bytes are single-byte checks; everything at 0x80 and above
	# is measured and matched against the handful of multi-byte code points
	# the spec singles out (Unicode spaces, NEL/LS/PS, BOM, direction marks).
	# Every other scalar value — letters, digits, emoji, punctuation — is
	# `Ident`: bare identifiers are "anything but the disallowed list".
	# ---------------------------------------------------------------

	CharKind : [Struct(U8), Ws, Nl, Bad, Ident, Eof]

	is_digit : U8 -> Bool
	is_digit = |b| b >= 0x30 and b <= 0x39

	is_structural_byte : U8 -> Bool
	is_structural_byte = |b| match b {
		0x28 | 0x29 | 0x7b | 0x7d | 0x5b | 0x5d | 0x2f | 0x5c | 0x22 | 0x23 | 0x3b | 0x3d => Bool.True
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

	# The multi-byte Unicode code points the spec calls out by name. Anything
	# else at or above 0x80 is an ordinary identifier character.
	multibyte_kind : List(U8) -> CharKind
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

	# The next character in `bytes`, however many bytes it takes.
	scan_char : List(U8) -> { len : U64, kind : CharKind }
	scan_char = |bytes| match bytes {
		[] => { len: 0, kind: Eof }
		[0x0d, 0x0a, ..] => { len: 2, kind: Nl }
		[0x0a, ..] | [0x0b, ..] | [0x0c, ..] | [0x0d, ..] => { len: 1, kind: Nl }
		[0x09, ..] | [0x20, ..] => { len: 1, kind: Ws }
		[b, ..] if b <= 0x08 or (b >= 0x0e and b <= 0x1f) or b == 0x7f => { len: 1, kind: Bad }
		[b, ..] if is_structural_byte(b) => { len: 1, kind: Struct(b) }
		[b, ..] if b < 0x80 => { len: 1, kind: Ident }
		[b, ..] => {
			len = utf8_len(b)
			{ len: len, kind: multibyte_kind(List.take_first(bytes, len)) }
		}
	}

	drop : List(U8), U64 -> List(U8)
	drop = |bytes, n| List.drop_first(bytes, n)

	starts_with : List(U8), List(U8) -> Bool
	starts_with = |bytes, prefix| List.len(bytes) >= List.len(prefix) and List.take_first(bytes, List.len(prefix)) == prefix

	compare_bytes : List(U8), List(U8) -> [LT, EQ, GT]
	compare_bytes = |a, b| match (a, b) {
		([], []) => EQ
		([], _) => LT
		(_, []) => GT
		([x, .. as xs], [y, .. as ys]) => if x < y {
			LT
		} else if x > y {
			GT
		} else {
			compare_bytes(xs, ys)
		}
	}

	# ---------------------------------------------------------------
	# Whitespace, comments, and line continuations.
	# ---------------------------------------------------------------

	parse_multiline_comment : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	parse_multiline_comment = |bytes| {
		# bytes starts with "/*"; comments nest, so track a depth.
		go : List(U8), U64 -> Try(List(U8), [Invalid(Str), ..])
		go = |rest, depth| match rest {
			[] => Err(Invalid("unterminated block comment"))
			[0x2a, 0x2f, .. as more] => if depth == 1 {
				Ok(more)
			} else {
				go(more, depth - 1)
			}
			[0x2f, 0x2a, .. as more] => go(more, depth + 1)
			[_, .. as more] => go(more, depth)
		}
		go(drop(bytes, 2), 1)
	}

	# bytes starts with "//"; always succeeds, consuming through its own
	# terminating newline (or eof), since that is part of the comment itself.
	parse_single_line_comment : List(U8) -> List(U8)
	parse_single_line_comment = |bytes| {
		go : List(U8) -> List(U8)
		go = |rest| match rest {
			[] => []
			[0x0d, 0x0a, .. as more] => more
			[0x0a, .. as more] | [0x0b, .. as more] | [0x0c, .. as more] | [0x0d, .. as more] => more
			[_, .. as more] => go(more)
		}
		go(drop(bytes, 2))
	}

	# ws := unicode-space | multi-line-comment
	skip_ws_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	skip_ws_star = |bytes| match scan_char(bytes).kind {
		Ws => skip_ws_star(drop(bytes, scan_char(bytes).len))
		_ =>
			if starts_with(bytes, [0x2f, 0x2a]) {
				rest = parse_multiline_comment(bytes)?
				skip_ws_star(rest)
			} else {
				Ok(bytes)
			}
		}

	# escline := '\' ws* (single-line-comment | newline | eof) ; bytes starts with '\'.
	try_escline : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	try_escline = |bytes| {
		after_ws = skip_ws_star(drop(bytes, 1))?
		match after_ws {
			[] => Ok([])
			[0x2f, 0x2f, ..] => Ok(parse_single_line_comment(after_ws))
			_ => match scan_char(after_ws).kind {
				Nl => Ok(drop(after_ws, scan_char(after_ws).len))
				_ => Err(Invalid("line continuation must end in a comment, newline, or eof"))
			}
		}
	}

	# node-space := ws* escline ws* | ws+  (unrolled: any interleaving of ws units and esclines)
	skip_node_space_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	skip_node_space_star = |bytes| match scan_char(bytes).kind {
		Ws => skip_node_space_star(drop(bytes, scan_char(bytes).len))
		_ =>
			if starts_with(bytes, [0x2f, 0x2a]) {
				rest = parse_multiline_comment(bytes)?
				skip_node_space_star(rest)
			} else if starts_with(bytes, [0x5c]) {
				rest = try_escline(bytes)?
				skip_node_space_star(rest)
			} else {
				Ok(bytes)
			}
		}

	# line-space := node-space | newline | single-line-comment
	skip_line_space_star : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	skip_line_space_star = |bytes| match scan_char(bytes).kind {
		Ws => skip_line_space_star(drop(bytes, scan_char(bytes).len))
		Nl => skip_line_space_star(drop(bytes, scan_char(bytes).len))
		_ =>
			if starts_with(bytes, [0x2f, 0x2a]) {
				rest = parse_multiline_comment(bytes)?
				skip_line_space_star(rest)
			} else if starts_with(bytes, [0x2f, 0x2f]) {
				skip_line_space_star(parse_single_line_comment(bytes))
			} else if starts_with(bytes, [0x5c]) {
				rest = try_escline(bytes)?
				skip_line_space_star(rest)
			} else {
				Ok(bytes)
			}
		}

	at_node_end : List(U8) -> Bool
	at_node_end = |bytes| match bytes {
		[] => Bool.True
		[0x2f, 0x2f, ..] => Bool.True
		[0x3b, ..] => Bool.True
		[0x7d, ..] => Bool.True
		_ => scan_char(bytes).kind == Nl
	}

	consume_node_terminator : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	consume_node_terminator = |bytes| match bytes {
		[] => Ok([])
		[0x2f, 0x2f, ..] => Ok(parse_single_line_comment(bytes))
		[0x3b, .. as rest] => Ok(rest)
		[0x7d, ..] => Ok(bytes)
		_ => {
			info = scan_char(bytes)
			if info.kind == Nl {
				Ok(drop(bytes, info.len))
			} else {
				Err(Invalid("expected a node terminator"))
			}
		}
	}

	# A value/number/identifier token must be followed by a valid separator: a
	# node-space unit, a real newline, one of `;}`, a comment, an escline, or
	# eof. `{` is included too: node-space* before a children block may be
	# empty (`foo123{bar}` is a name then a children block, not one token).
	# `=` is included for the same reason a property key's string is a token
	# in its own right: `prop=val` has no space before the marker. `)` closes
	# a type annotation's content, which is a token too: `(type)`.
	valid_after_token : List(U8) -> Bool
	valid_after_token = |bytes| match bytes {
		[] => Bool.True
		[0x3b, ..] | [0x7d, ..] | [0x7b, ..] | [0x3d, ..] | [0x29, ..] => Bool.True
		[0x2f, 0x2f, ..] | [0x2f, 0x2a, ..] | [0x2f, 0x2d, ..] | [0x5c, ..] => Bool.True
		_ => match scan_char(bytes).kind {
			Ws | Nl => Bool.True
			_ => Bool.False
		}
	}

	finish_token : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	finish_token = |bytes| if valid_after_token(bytes) {
		Ok(bytes)
	} else {
		Err(Invalid("unexpected character after a token"))
	}

	# ---------------------------------------------------------------
	# Strings: identifiers, quoted strings (single and multi-line), raw
	# strings (single and multi-line).
	# ---------------------------------------------------------------

	disallowed_keyword_identifiers : List(Str)
	disallowed_keyword_identifiers = ["true", "false", "null", "inf", "-inf", "nan"]

	# non-initial-characters, applied to the first scalar of a bare identifier.
	bare_identifier_start_ok : List(U8) -> Bool
	bare_identifier_start_ok = |bytes| match bytes {
		[b, ..] if is_digit(b) => Bool.False
		[s, d, ..] if (s == 0x2b or s == 0x2d) and is_digit(d) => Bool.False
		[s, 0x2e, d, ..] if (s == 0x2b or s == 0x2d) and is_digit(d) => Bool.False
		[0x2e, d, ..] if is_digit(d) => Bool.False
		_ => match scan_char(bytes).kind {
			Ident => Bool.True
			_ => Bool.False
		}
	}

	# True for a byte sequence that looks like the start of a number or the
	# "almost a number" pattern the spec disallows outright (`.1`, `+.5`):
	# values dispatch on this before falling back to an identifier.
	looks_like_number_start : List(U8) -> Bool
	looks_like_number_start = |bytes| match bytes {
		[b, ..] if is_digit(b) => Bool.True
		[s, d, ..] if (s == 0x2b or s == 0x2d) and is_digit(d) => Bool.True
		_ => Bool.False
	}

	almost_number_error : List(U8) -> Bool
	almost_number_error = |bytes| match bytes {
		[s, 0x2e, d, ..] if (s == 0x2b or s == 0x2d) and is_digit(d) => Bool.True
		[0x2e, d, ..] if is_digit(d) => Bool.True
		_ => Bool.False
	}

	parse_bare_identifier : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_bare_identifier = |bytes| {
		if Bool.not(bare_identifier_start_ok(bytes)) {
			Err(Invalid("expected an identifier"))
		} else {
			go : List(U8), List(U8) -> { name : List(U8), rest : List(U8) }
			go = |acc, remaining| match scan_char(remaining).kind {
				Ident => {
					len = scan_char(remaining).len
					go(List.concat(acc, List.take_first(remaining, len)), drop(remaining, len))
				}
				_ => { name: acc, rest: remaining }
			}
			found = go([], bytes)
			name = Str.from_utf8_lossy(found.name)
			if List.any(disallowed_keyword_identifiers, |kw| kw == name) {
				Err(Invalid("'${name}' must be quoted, not a bare identifier"))
			} else {
				rest = finish_token(found.rest)?
				Ok({ value: name, rest: rest })
			}
		}
	}

	hex_digit_value : U8 -> I128
	hex_digit_value = |b|
		if is_digit(b) {
			(b - 0x30).to_i128()
		} else if b >= 0x61 and b <= 0x66 {
			(b - 0x61).to_i128() + 10
		} else {
			(b - 0x41).to_i128() + 10
		}

	# Decodes the escapes shared by quoted and multi-line strings, applied to
	# a body that (for multi-line strings) has already had its whitespace
	# escapes resolved and its indentation stripped.
	decode_escapes : List(U8) -> Try(Str, [Invalid(Str), ..])
	decode_escapes = |body| {
		go : List(U8), List(U8) -> Try(List(U8), [Invalid(Str), ..])
		go = |acc, remaining| match remaining {
			[] => Ok(acc)
			[0x5c, 0x6e, .. as more] => go(List.append(acc, 0x0a), more)
			[0x5c, 0x72, .. as more] => go(List.append(acc, 0x0d), more)
			[0x5c, 0x74, .. as more] => go(List.append(acc, 0x09), more)
			[0x5c, 0x5c, .. as more] => go(List.append(acc, 0x5c), more)
			[0x5c, 0x22, .. as more] => go(List.append(acc, 0x22), more)
			[0x5c, 0x62, .. as more] => go(List.append(acc, 0x08), more)
			[0x5c, 0x66, .. as more] => go(List.append(acc, 0x0c), more)
			[0x5c, 0x73, .. as more] => go(List.append(acc, 0x20), more)
			[0x5c, 0x75, 0x7b, .. as more] => {
				hex = take_hex_digits(more, 0)
				match hex {
					Ok(h) => {
						rest_after = drop(more, List.len(h.digits) + 1)
						cp = List.fold(h.digits, 0, |acc2, d| acc2 * 16 + hex_digit_value(d))
						if cp > 0x10ffff or (cp >= 0xd800 and cp <= 0xdfff) or List.is_empty(h.digits) {
							Err(Invalid("invalid unicode escape"))
						} else {
							go(List.concat(acc, encode_utf8(cp)), rest_after)
						}
					}
					Err(e) => Err(e)
				}
			}
			# Escaped whitespace: `\` followed by one or more literal
			# whitespace/newline characters is discarded entirely. A
			# multi-line string's body already had this resolved (and
			# dedented) before reaching here; a single-line quoted string's
			# has not, so it is handled in this same pass.
			[0x5c, .. as more] =>
				match scan_char(more).kind {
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
				[b, .. as more] if is_hex_digit_byte(b) => {
					rest = take_hex_digits(more, count + 1)?
					Ok({ digits: List.prepend(rest.digits, b) })
				}
				[0x7d, ..] => Ok({ digits: [] })
				_ => Err(Invalid("unterminated unicode escape"))
			}
		}

	is_hex_digit_byte : U8 -> Bool
	is_hex_digit_byte = |b| is_digit(b) or (b >= 0x61 and b <= 0x66) or (b >= 0x41 and b <= 0x46)

	to_byte : I128 -> U8
	to_byte = |n| match n.to_u8_try() {
		Ok(b) => b
		Err(_) => 0
	}

	to_u64 : I128 -> U64
	to_u64 = |n| match n.to_u64_try() {
		Ok(u) => u
		Err(_) => 0
	}

	encode_utf8 : I128 -> List(U8)
	encode_utf8 = |cp|
		if cp < 0x80 {
			[to_byte(cp)]
		} else if cp < 0x800 {
			[to_byte(0xc0 + (cp // 64)), to_byte(0x80 + (cp % 64))]
		} else if cp < 0x10000 {
			[to_byte(0xe0 + (cp // 4096)), to_byte(0x80 + ((cp // 64) % 64)), to_byte(0x80 + (cp % 64))]
		} else {
			[
				to_byte(0xf0 + (cp // 262144)),
				to_byte(0x80 + ((cp // 4096) % 64)),
				to_byte(0x80 + ((cp // 64) % 64)),
				to_byte(0x80 + (cp % 64)),
			]
		}

	# Reads a single-line quoted string's raw body up to the closing `"`,
	# rejecting a literal unescaped newline, and returns the still-encoded
	# body (escapes not yet decoded) so multi-line strings can share this scan
	# for their opening/closing logic if needed. Whitespace escapes and other
	# escapes are both just copied through untouched here; decoding happens
	# once, in `decode_escapes`, after any dedent.
	scan_quoted_body : List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	scan_quoted_body = |bytes| {
		go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
		go = |acc, remaining| match remaining {
			[0x22, .. as more] => Ok({ body: acc, rest: more })
			[] => Err(Invalid("unterminated string"))
			[0x5c, 0x75, 0x7b, .. as more] => {
				hex = take_hex_digits(more, 0)?
				go(List.concat(List.concat(acc, [0x5c, 0x75, 0x7b]), List.take_first(more, List.len(hex.digits) + 1)), drop(more, List.len(hex.digits) + 1))
			}
			# Escaped whitespace spans a run of one or more literal
			# whitespace/newline characters, not just the one right after
			# the backslash — including further literal newlines, which
			# would otherwise be illegal in a single-line string.
			[0x5c, .. as more] if is_ws_or_nl_start(more) => {
				run = take_ws_or_nl_run(more)
				go(List.concat(List.concat(acc, [0x5c]), run.taken), run.rest)
			}
			[0x5c, b, .. as more] => go(List.concat(acc, [0x5c, b]), more)
			[_, ..] => {
				info = scan_char(remaining)
				if info.kind == Nl or info.kind == Bad {
					Err(Invalid("illegal character in a single-line string"))
				} else {
					go(List.concat(acc, List.take_first(remaining, info.len)), drop(remaining, info.len))
				}
			}
		}
		go([], bytes)
	}

	parse_single_line_quoted : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_single_line_quoted = |bytes| {
		scanned = scan_quoted_body(drop(bytes, 1))?
		value = decode_escapes(scanned.body)?
		rest = finish_token(scanned.rest)?
		Ok({ value: value, rest: rest })
	}

	# Removes whitespace escapes (`\` followed by one or more literal
	# whitespace/newline characters) from a multi-line string's raw body,
	# leaving every other escape untouched for `decode_escapes` to resolve
	# later, per the spec's required order.
	resolve_ws_escapes : List(U8) -> List(U8)
	resolve_ws_escapes = |bytes| {
		go : List(U8), List(U8) -> List(U8)
		go = |acc, remaining| match remaining {
			[] => acc
			[0x5c, .. as more] => {
				info = scan_char(more)
				if info.kind == Ws or info.kind == Nl {
					go(acc, skip_ws_or_nl_run(more))
				} else {
					match more {
						[0x75, 0x7b, .. as after] => {
							end = find_brace(after)
							go(List.concat(List.concat(acc, [0x5c, 0x75, 0x7b]), List.take_first(after, end + 1)), drop(after, end + 1))
						}
						[b, .. as after] => go(List.concat(acc, [0x5c, b]), after)
						[] => List.append(acc, 0x5c)
					}
				}
			}
			[b, .. as more] => go(List.append(acc, b), more)
		}
		go([], bytes)
	}

	skip_ws_or_nl_run : List(U8) -> List(U8)
	skip_ws_or_nl_run = |bytes| match scan_char(bytes).kind {
		Ws | Nl => skip_ws_or_nl_run(drop(bytes, scan_char(bytes).len))
		_ => bytes
	}

	is_ws_or_nl_start : List(U8) -> Bool
	is_ws_or_nl_start = |bytes| match scan_char(bytes).kind {
		Ws | Nl => Bool.True
		_ => Bool.False
	}

	take_ws_or_nl_run : List(U8) -> { taken : List(U8), rest : List(U8) }
	take_ws_or_nl_run = |bytes| match scan_char(bytes).kind {
		Ws | Nl => {
			len = scan_char(bytes).len
			found = take_ws_or_nl_run(drop(bytes, len))
			{ taken: List.concat(List.take_first(bytes, len), found.taken), rest: found.rest }
		}
		_ => { taken: [], rest: bytes }
	}

	find_brace : List(U8) -> U64
	find_brace = |bytes| match bytes {
		[0x7d, ..] => 0
		[_, .. as more] => 1 + find_brace(more)
		[] => 0
	}

	# Finds the first raw occurrence of a run of `quote_count` `"` bytes, not
	# counting one that's backslash-escaped (`\"""`, escaping the delimiter
	# itself, must not end the string early).
	find_closing_quotes : List(U8), U64 -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	find_closing_quotes = |bytes, quote_count| {
		go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
		go = |acc, remaining| match remaining {
			[] => Err(Invalid("unterminated multi-line string"))
			[0x5c, b, .. as more] => go(List.concat(acc, [0x5c, b]), more)
			[0x22, ..] if starts_with(remaining, List.repeat(0x22, quote_count)) =>
				Ok({ body: acc, rest: drop(remaining, quote_count) })
			[b, .. as more] => go(List.append(acc, b), more)
		}
		go([], bytes)
	}

	# Whether every character in `bytes` is a (possibly multi-byte)
	# whitespace scalar. Checking byte-by-byte would misclassify a
	# continuation byte of something like NBSP or EM SPACE on its own.
	is_all_ws : List(U8) -> Bool
	is_all_ws = |bytes| match bytes {
		[] => Bool.True
		_ => match scan_char(bytes).kind {
			Ws => is_all_ws(drop(bytes, scan_char(bytes).len))
			_ => Bool.False
		}
	}

	# Splits a multi-line string's whitespace-escape-resolved body into
	# lines, checks the final line is whitespace-only (the dedent prefix),
	# and strips that prefix from every other, non-blank line.
	dedent_lines : List(U8) -> Try(List(U8), [Invalid(Str), ..])
	dedent_lines = |resolved| {
		lines = split_lines(resolved)
		n = List.len(lines)
		if n == 0 {
			Ok([])
		} else {
			prefix = List.get(lines, n - 1) ? |_| Invalid("unreachable")
			if Bool.not(is_all_ws(prefix)) {
				Err(Invalid("multi-line string's final line must be whitespace only"))
			} else {
				content_lines = List.take_first(lines, n - 1)
				stripped = List.map_try(content_lines, |line| strip_prefix_line(line, prefix))?
				Ok(join_with_newline(stripped))
			}
		}
	}

	strip_prefix_line : List(U8), List(U8) -> Try(List(U8), [Invalid(Str), ..])
	strip_prefix_line = |line, prefix|
		if is_all_ws(line) {
			Ok([])
		} else if starts_with(line, prefix) {
			Ok(drop(line, List.len(prefix)))
		} else {
			Err(Invalid("multi-line string line does not match the closing indentation"))
		}

	split_lines : List(U8) -> List(List(U8))
	split_lines = |bytes| {
		go : List(U8), List(U8), List(List(U8)) -> List(List(U8))
		go = |acc, remaining, lines| match remaining {
			[] => List.append(lines, acc)
			[0x0a, .. as more] => go([], more, List.append(lines, acc))
			[b, .. as more] => go(List.append(acc, b), more, lines)
		}
		go([], bytes, [])
	}

	join_with_newline : List(List(U8)) -> List(U8)
	join_with_newline = |lines| match lines {
		[] => []
		[only] => only
		[first, .. as rest] => List.concat(List.concat(first, [0x0a]), join_with_newline(rest))
	}

	parse_multiline_quoted : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_multiline_quoted = |bytes| {
		after_open = drop(bytes, 3)
		if scan_char(after_open).kind != Nl {
			Err(Invalid("a multi-line string must start with a newline after \"\"\""))
		} else {
			body_start = drop(after_open, scan_char(after_open).len)
			found = find_closing_quotes(body_start, 3)?
			resolved = resolve_ws_escapes(found.body)
			dedented = dedent_lines(resolved)?
			value = decode_escapes(dedented)?
			rest = finish_token(found.rest)?
			Ok({ value: value, rest: rest })
		}
	}

	count_leading_hashes : List(U8) -> U64
	count_leading_hashes = |bytes| match bytes {
		[0x23, .. as more] => 1 + count_leading_hashes(more)
		_ => 0
	}

	parse_raw_string : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_raw_string = |bytes| {
		hashes = count_leading_hashes(bytes)
		after_hashes = drop(bytes, hashes)
		match after_hashes {
			[0x22, 0x22, 0x22, .. as more] => {
				after_open = more
				if scan_char(after_open).kind != Nl {
					Err(Invalid("a multi-line raw string must start with a newline"))
				} else {
					body_start = drop(after_open, scan_char(after_open).len)
					closer = List.concat([0x22, 0x22, 0x22], List.repeat(0x23, hashes))
					found = find_closing_raw(body_start, closer, Bool.True)?
					dedented = dedent_lines(found.body)?
					rest = finish_token(found.rest)?
					Ok({ value: Str.from_utf8_lossy(dedented), rest: rest })
				}
			}
			[0x22, .. as more] => {
				closer = List.concat([0x22], List.repeat(0x23, hashes))
				found = find_closing_raw(more, closer, Bool.False)?
				rest = finish_token(found.rest)?
				Ok({ value: Str.from_utf8_lossy(found.body), rest: rest })
			}
			_ => Err(Invalid("expected a raw string after #"))
		}
	}

	# `multiline` allows literal newlines in the body (the triple-quote
	# form); a single-line raw string must not contain one.
	find_closing_raw : List(U8), List(U8), Bool -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
	find_closing_raw = |bytes, closer, multiline| {
		go : List(U8), List(U8) -> Try({ body : List(U8), rest : List(U8) }, [Invalid(Str), ..])
		go = |acc, remaining| match remaining {
			[] => Err(Invalid("unterminated raw string"))
			[0x22, ..] if starts_with(remaining, closer) => Ok({ body: acc, rest: drop(remaining, List.len(closer)) })
			[b, .. as more] =>
				if Bool.not(multiline) and scan_char(remaining).kind == Nl {
					Err(Invalid("a single-line raw string cannot contain a literal newline"))
				} else {
					go(List.append(acc, b), more)
				}
			}
		go([], bytes)
	}

	# A String, used for node names, property keys, and type-annotation
	# content. Never a number or a keyword — those are `Value`-only.
	parse_string : List(U8) -> Try({ value : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_string = |bytes| match bytes {
		[0x22, 0x22, 0x22, ..] => parse_multiline_quoted(bytes)
		[0x22, ..] => parse_single_line_quoted(bytes)
		[0x23, ..] => parse_raw_string(bytes)
		_ => parse_bare_identifier(bytes)
	}

	# ---------------------------------------------------------------
	# Numbers, keywords.
	# ---------------------------------------------------------------

	valid_radix_digit : U8, I128 -> Bool
	valid_radix_digit = |b, radix| match radix {
		2 => b == 0x30 or b == 0x31
		8 => b >= 0x30 and b <= 0x37
		16 => is_hex_digit_byte(b)
		_ => Bool.False
	}

	# Consumes digits and underscores for the given radix; the caller has
	# already checked the first character is a valid, non-underscore digit.
	take_radix_digits : List(U8), I128, I128 -> { value : I128, rest : List(U8) }
	take_radix_digits = |bytes, radix, acc| match bytes {
		[b, .. as more] if valid_radix_digit(b, radix) => take_radix_digits(more, radix, acc * radix + hex_digit_value(b))
		[0x5f, .. as more] => take_radix_digits(more, radix, acc)
		_ => { value: acc, rest: bytes }
	}

	parse_radix_number : List(U8), I128, Bool -> Try({ body : Body, rest : List(U8) }, [Invalid(Str), ..])
	parse_radix_number = |bytes, radix, negative| match bytes {
		[b, ..] if valid_radix_digit(b, radix) => {
			found = take_radix_digits(bytes, radix, 0)
			value = if negative {
				-found.value
			} else {
				found.value
			}
			rest = finish_token(found.rest)?
			Ok({ body: Integer(value), rest: rest })
		}
		_ => Err(Invalid("expected a digit"))
	}

	# Consumes a run of digit/underscore characters, returning the digits
	# (underscores dropped) as text, for use in the printed canonical form.
	take_decimal_digits : List(U8) -> { digits : List(U8), rest : List(U8) }
	take_decimal_digits = |bytes| {
		go : List(U8), List(U8) -> { digits : List(U8), rest : List(U8) }
		go = |acc, remaining| match remaining {
			[b, .. as more] if is_digit(b) => go(List.append(acc, b), more)
			[0x5f, .. as more] => go(acc, more)
			_ => { digits: acc, rest: remaining }
		}
		go([], bytes)
	}

	strip_leading_zeros : List(U8) -> List(U8)
	strip_leading_zeros = |digits| match digits {
		[0x30, .. as more] if Bool.not(List.is_empty(more)) => strip_leading_zeros(more)
		_ => digits
	}

	parse_decimal_number : List(U8), Bool -> Try({ body : Body, rest : List(U8) }, [Invalid(Str), ..])
	parse_decimal_number = |bytes, negative| {
		int_part = take_decimal_digits(bytes)
		if List.is_empty(int_part.digits) {
			Err(Invalid("expected a digit"))
		} else {
			match int_part.rest {
				[0x2e, d, .. as more] if is_digit(d) => {
					frac = take_decimal_digits(List.prepend(more, d))
					after_frac = frac.rest
					match after_frac {
						[e, .. as more2] if e == 0x65 or e == 0x45 => {
							exp = parse_exponent(more2)?
							rest = finish_token(exp.rest)?
							text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}.${str_digits(frac.digits)}E${exp.text}"
							Ok({ body: Decimal(text), rest: rest })
						}
						_ => {
							rest = finish_token(after_frac)?
							text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}.${str_digits(frac.digits)}"
							Ok({ body: Decimal(text), rest: rest })
						}
					}
				}
				[0x2e, ..] => Err(Invalid("a fraction needs a digit after the decimal point"))
				[e, .. as more2] if e == 0x65 or e == 0x45 => {
					exp = parse_exponent(more2)?
					rest = finish_token(exp.rest)?
					text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}E${exp.text}"
					Ok({ body: Decimal(text), rest: rest })
				}
				_ => {
					rest = finish_token(int_part.rest)?
					digits = strip_leading_zeros(int_part.digits)
					value = List.fold(digits, 0, |acc, b| acc * 10 + (b - 0x30).to_i128())
					Ok({
						body: Integer(
							if negative {
								-value
							} else {
								value
							},
						),
						rest: rest,
					})
				}
			}
		}
	}

	sign_text : Bool -> Str
	sign_text = |negative| if negative {
		"-"
	} else {
		""
	}

	str_digits : List(U8) -> Str
	str_digits = |digits| if List.is_empty(digits) {
		"0"
	} else {
		Str.from_utf8_lossy(digits)
	}

	parse_exponent : List(U8) -> Try({ text : Str, rest : List(U8) }, [Invalid(Str), ..])
	parse_exponent = |bytes| {
		(neg, after_sign) = match bytes {
			[0x2b, .. as more] => (Bool.False, more)
			[0x2d, .. as more] => (Bool.True, more)
			_ => (Bool.False, bytes)
		}
		digits = take_decimal_digits(after_sign)
		if List.is_empty(digits.digits) {
			Err(Invalid("expected exponent digits"))
		} else {
			# The exponent's sign is always shown, even when the source omitted
			# a `+`: the corpus prints `1e10` back as `1E+10`.
			sign = if neg {
				"-"
			} else {
				"+"
			}
			Ok({ text: "${sign}${str_digits(strip_leading_zeros(digits.digits))}", rest: digits.rest })
		}
	}

	parse_number : List(U8) -> Try({ body : Body, rest : List(U8) }, [Invalid(Str), ..])
	parse_number = |bytes| {
		(negative, unsigned) = match bytes {
			[0x2b, .. as more] => (Bool.False, more)
			[0x2d, .. as more] => (Bool.True, more)
			_ => (Bool.False, bytes)
		}
		match unsigned {
			[0x30, 0x78, .. as more] => parse_radix_number(more, 16, negative)
			[0x30, 0x6f, .. as more] => parse_radix_number(more, 8, negative)
			[0x30, 0x62, .. as more] => parse_radix_number(more, 2, negative)
			_ => parse_decimal_number(unsigned, negative)
		}
	}

	keyword_bodies : List({ word : Str, body : Body })
	keyword_bodies = [
		{ word: "true", body: Boolean(Bool.True) },
		{ word: "false", body: Boolean(Bool.False) },
		{ word: "null", body: Null },
		{ word: "inf", body: Decimal("#inf") },
		{ word: "-inf", body: Decimal("#-inf") },
		{ word: "nan", body: Decimal("#nan") },
	]

	# bytes starts with '#'. Tries every keyword by exact byte match; falls
	# back to a raw string, since `#"..."#` also opens with `#`.
	parse_hash_value : List(U8) -> Try({ body : Body, rest : List(U8) }, [Invalid(Str), ..])
	parse_hash_value = |bytes| {
		matched = List.first(List.keep_if(keyword_bodies, |kw| starts_with(bytes, List.concat([0x23], kw.word.to_utf8()))))
		match matched {
			Ok(kw) => {
				rest = finish_token(drop(bytes, 1 + List.len(kw.word.to_utf8())))?
				Ok({ body: kw.body, rest: rest })
			}
			Err(_) => {
				raw = parse_raw_string(bytes)?
				Ok({ body: Text(raw.value), rest: raw.rest })
			}
		}
	}

	parse_type_annotation : List(U8) -> Try({ ann : Annotation, rest : List(U8) }, [Invalid(Str), ..])
	parse_type_annotation = |bytes| match bytes {
		[0x28, .. as more] => {
			after_ws = skip_ws_star(more)?
			found = parse_string(after_ws)?
			after_ws2 = skip_ws_star(found.rest)?
			match after_ws2 {
				[0x29, .. as rest] => Ok({ ann: Typed(found.value), rest: rest })
				_ => Err(Invalid("expected ) to close a type annotation"))
			}
		}
		_ => Ok({ ann: Untyped, rest: bytes })
	}

	parse_body : List(U8) -> Try({ body : Body, rest : List(U8) }, [Invalid(Str), ..])
	parse_body = |bytes| match bytes {
		[0x23, ..] => parse_hash_value(bytes)
		[0x22, ..] => {
			s = parse_string(bytes)?
			Ok({ body: Text(s.value), rest: s.rest })
		}
		_ =>
			if looks_like_number_start(bytes) {
				parse_number(bytes)
			} else if almost_number_error(bytes) {
				Err(Invalid("a number needs an integer digit before the decimal point"))
			} else {
				s = parse_string(bytes)?
				Ok({ body: Text(s.value), rest: s.rest })
			}
		}

	parse_value : List(U8) -> Try({ value : Value, rest : List(U8) }, [Invalid(Str), ..])
	parse_value = |bytes| {
		ann = parse_type_annotation(bytes)?
		after_ws = skip_node_space_star(ann.rest)?
		found = parse_body(after_ws)?
		Ok({ value: { ty: ann.ann, body: found.body }, rest: found.rest })
	}

	# ---------------------------------------------------------------
	# Nodes.
	# ---------------------------------------------------------------

	EntryKind : [ArgEntry(Value), PropEntry(Prop)]

	parse_prop_or_arg : List(U8) -> Try({ kind : EntryKind, rest : List(U8) }, [Invalid(Str), ..])
	parse_prop_or_arg = |bytes| match bytes {
		[0x28, ..] => {
			v = parse_value(bytes)?
			Ok({ kind: ArgEntry(v.value), rest: v.rest })
		}
		_ if looks_like_number_start(bytes) or starts_with(bytes, [0x23]) => {
			v = parse_value(bytes)?
			Ok({ kind: ArgEntry(v.value), rest: v.rest })
		}
		_ => {
			key = parse_string(bytes)?
			after_ws = skip_node_space_star(key.rest)?
			match after_ws {
				[0x3d, .. as more] => {
					after_ws2 = skip_node_space_star(more)?
					v = parse_value(after_ws2)?
					Ok({ kind: PropEntry({ key: key.value, value: v.value }), rest: v.rest })
				}
				_ => Ok({ kind: ArgEntry({ ty: Untyped, body: Text(key.value) }), rest: key.rest })
			}
		}
	}

	NodeOutcome : [Kept(Node), Discarded]

	parse_base_node : List(U8) -> Try({ outcome : NodeOutcome, rest : List(U8) }, [Invalid(Str), ..])
	parse_base_node = |bytes| {
		(slashdashed, after_dash) =
			if starts_with(bytes, [0x2f, 0x2d]) {
				(Bool.True, bytes)
			} else {
				(Bool.False, bytes)
			}
		start = if slashdashed {
			skip_line_space_star(drop(after_dash, 2))?
		} else {
			after_dash
		}
		ann = parse_type_annotation(start)?
		after_ws = skip_node_space_star(ann.rest)?
		name = parse_string(after_ws)?
		entries = parse_entries(name.rest, [], [])?
		found_children = parse_children_phase(entries.rest, [], Bool.False)?
		node = Node.{ ty: ann.ann, name: name.value, args: entries.args, props: entries.props, children: found_children.children }
		outcome = if slashdashed {
			Discarded
		} else {
			Kept(node)
		}
		Ok({ outcome: outcome, rest: found_children.rest })
	}

	# Entries (args and props, slashdash-commented or not) come first; a
	# children block — any number of slashdashed ones around at most one real
	# one — comes last. Once any children marker (real or slashdashed) has
	# been seen, no further args or props are allowed: `foo123{bar}foo` is
	# refused for exactly this reason.
	parse_entries : List(U8), List(Value), List(Prop) -> Try({ args : List(Value), props : List(Prop), rest : List(U8) }, [Invalid(Str), ..])
	parse_entries = |bytes, args, props| {
		after_space = skip_node_space_star(bytes)?
		if at_node_end(after_space) or starts_with(after_space, [0x7b]) {
			Ok({ args: args, props: props, rest: after_space })
		} else if starts_with(after_space, [0x2f, 0x2d]) {
			after_dash = skip_line_space_star(drop(after_space, 2))?
			if starts_with(after_dash, [0x7b]) {
				Ok({ args: args, props: props, rest: after_space })
			} else {
				found = parse_prop_or_arg(after_dash)?
				parse_entries(found.rest, args, props)
			}
		} else {
			found = parse_prop_or_arg(after_space)?
			match found.kind {
				ArgEntry(v) => parse_entries(found.rest, List.append(args, v), props)
				PropEntry(p) => parse_entries(found.rest, args, List.append(props, p))
			}
		}
	}

	parse_children_phase : List(U8), List(Node), Bool -> Try({ children : List(Node), rest : List(U8) }, [Invalid(Str), ..])
	parse_children_phase = |bytes, children, has_real| {
		after_space = skip_node_space_star(bytes)?
		if at_node_end(after_space) {
			Ok({ children: children, rest: after_space })
		} else if starts_with(after_space, [0x2f, 0x2d]) {
			after_dash = skip_line_space_star(drop(after_space, 2))?
			if starts_with(after_dash, [0x7b]) {
				found = parse_children(after_dash)?
				parse_children_phase(found.rest, children, has_real)
			} else {
				Err(Invalid("only a children block may follow a slashdash here"))
			}
		} else if starts_with(after_space, [0x7b]) {
			if has_real {
				Err(Invalid("a node may have only one children block"))
			} else {
				found = parse_children(after_space)?
				parse_children_phase(found.rest, found.children, Bool.True)
			}
		} else {
			Err(Invalid("expected a children block or the end of the node"))
		}
	}

	# bytes starts with '{'.
	parse_children : List(U8) -> Try({ children : List(Node), rest : List(U8) }, [Invalid(Str), ..])
	parse_children = |bytes| {
		found = parse_nodes(drop(bytes, 1))?
		match found.rest {
			[0x7d, .. as rest] => Ok({ children: found.nodes, rest: rest })
			_ => Err(Invalid("expected } to close a children block"))
		}
	}

	parse_nodes : List(U8) -> Try({ nodes : List(Node), rest : List(U8) }, [Invalid(Str), ..])
	parse_nodes = |bytes| {
		go : List(U8), List(Node) -> Try({ nodes : List(Node), rest : List(U8) }, [Invalid(Str), ..])
		go = |remaining, acc| {
			after_space = skip_line_space_star(remaining)?
			if List.is_empty(after_space) or starts_with(after_space, [0x7d]) {
				Ok({ nodes: acc, rest: after_space })
			} else {
				found = parse_base_node(after_space)?
				after_terminator = consume_node_terminator(found.rest)?
				next_acc = match found.outcome {
					Kept(node) => List.append(acc, node)
					Discarded => acc
				}
				go(after_terminator, next_acc)
			}
		}
		go(bytes, [])
	}

	parse : Str -> Try(Document, [Invalid(Str), ..])
	parse = |source| {
		bytes = source.to_utf8()
		without_bom = match bytes {
			[0xef, 0xbb, 0xbf, .. as rest] => rest
			_ => bytes
		}
		found = parse_nodes(without_bom)?
		if List.is_empty(found.rest) {
			Ok(found.nodes)
		} else {
			Err(Invalid("unexpected trailing content"))
		}
	}

	# ---------------------------------------------------------------
	# Printing: the corpus's canonical form. Every string-shaped thing (node
	# names, property keys, type-annotation content, and Text values) shares
	# one bare-vs-quoted decision, since the rule is the same everywhere: bare
	# if it round-trips as a bare identifier, quoted otherwise.
	# ---------------------------------------------------------------

	consumes_as_identifier : List(U8) -> Bool
	consumes_as_identifier = |bytes| match scan_char(bytes).kind {
		Ident => {
			len = scan_char(bytes).len
			rest = drop(bytes, len)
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
		0x5c => "\\\\"
		0x22 => "\\\""
		0x0a => "\\n"
		0x0d => "\\r"
		0x09 => "\\t"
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
			[b, ..] => {
				len = utf8_len(b)
				kind = multibyte_kind(List.take_first(bytes, len))
				if kind == Ident {
					"${Str.from_utf8_lossy(List.take_first(bytes, len))}${go(drop(bytes, len))}"
				} else {
					"\\u{${to_hex(decode_utf8(bytes, len))}}${go(drop(bytes, len))}"
				}
			}
		}
		"\"${go(s.to_utf8())}\""
	}

	decode_utf8 : List(U8), U64 -> I128
	decode_utf8 = |bytes, len| match len {
		1 => match bytes {
			[b, ..] => b.to_i128()
			_ => 0
		}
		2 => match bytes {
			[b0, b1, ..] => (b0 - 0xc0).to_i128() * 64 + (b1 - 0x80).to_i128()
			_ => 0
		}
		3 => match bytes {
			[b0, b1, b2, ..] => (b0 - 0xe0).to_i128() * 4096 + (b1 - 0x80).to_i128() * 64 + (b2 - 0x80).to_i128()
			_ => 0
		}
		_ => match bytes {
			[b0, b1, b2, b3, ..] => (b0 - 0xf0).to_i128() * 262144 + (b1 - 0x80).to_i128() * 4096 + (b2 - 0x80).to_i128() * 64 + (b3 - 0x80).to_i128()
			_ => 0
		}
	}

	hex_chars : Str
	hex_chars = "0123456789abcdef"

	to_hex : I128 -> Str
	to_hex = |n| if n < 16 {
		Str.from_utf8_lossy(List.take_first(List.drop_first(hex_chars.to_utf8(), to_u64(n)), 1))
	} else {
		"${to_hex(n // 16)}${to_hex(n % 16)}"
	}

	print_string : Str -> Str
	print_string = |s| if is_bare_printable(s) {
		s
	} else {
		quote_string(s)
	}

	print_annotation : Annotation -> Str
	print_annotation = |ann| match ann {
		Untyped => ""
		Typed(s) => "(${print_string(s)})"
	}

	print_body : Body -> Str
	print_body = |body| match body {
		Text(s) => print_string(s)
		Integer(i) => i.to_str()
		Decimal(text) => text
		Boolean(Bool.True) => "#true"
		Boolean(Bool.False) => "#false"
		Null => "#null"
	}

	print_value : Value -> Str
	print_value = |v| "${print_annotation(v.ty)}${print_body(v.body)}"

	dedupe_props : List(Prop) -> List(Prop)
	dedupe_props = |props| List.fold(props, [], |acc, p| List.append(List.keep_if(acc, |e| e.key != p.key), p))

	sorted_props : List(Prop) -> List(Prop)
	sorted_props = |props| List.sort_with(dedupe_props(props), |a, b| compare_bytes(a.key.to_utf8(), b.key.to_utf8()))

	indent_of : U64 -> Str
	indent_of = |depth| if depth == 0 {
		""
	} else {
		"    ${indent_of(depth - 1)}"
	}

	print_node : Node, U64 -> Str
	print_node = |node, depth| {
		indent = indent_of(depth)
		head_parts = List.concat(
			List.concat([print_string(node.name)], List.map(node.args, print_value)),
			List.map(sorted_props(node.props), |p| "${print_string(p.key)}=${print_value(p.value)}"),
		)
		head = "${indent}${print_annotation(node.ty)}${Str.join_with(head_parts, " ")}"
		if List.is_empty(node.children) {
			"${head}\n"
		} else {
			body = Str.join_with(List.map(node.children, |c| print_node(c, depth + 1)), "")
			"${head} {\n${body}${indent}}\n"
		}
	}

	# An empty document still canonicalizes to a single newline, per the
	# corpus (`empty.kdl`, `just_space.kdl`, ...): "a newline after the last
	# node" holds even when there is no last node.
	print : Document -> Str
	print = |document| if List.is_empty(document) {
		"\n"
	} else {
		Str.join_with(List.map(document, |n| print_node(n, 0)), "")
	}
}
