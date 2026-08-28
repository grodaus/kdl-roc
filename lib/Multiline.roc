# The one rule a Multiline body has (CONTEXT.md, Multiline): its last line is
# the indentation every other line is measured against. Its own module because
# the quoted and raw multi-line forms share it and nothing else, and because the
# printer never dedents — this is a rule with one direction, so it does not
# belong to the pair Spelling reads twice.

import Cursor
import Refusal

Multiline :: [].{
	# `body` is everything between the opener's newline and the closer.
	dedent : List(U8) -> Refusal.Or(List(U8))
	dedent = |body| {
		split = split_lines(body)
		if Bool.not(is_all_ws(split.last)) {
			Err(Refused(MultilineFinalLineNotBlank))
		} else {
			stripped = List.map_try(split.content, |line| strip_prefix_line(line, split.last))?
			Ok(join_with_newline(stripped))
		}
	}
}

# Whether every character in `bytes` is a (possibly multi-byte) whitespace
# scalar. Checking byte-by-byte would misclassify a continuation byte of
# something like NBSP or EM SPACE on its own.
is_all_ws : List(U8) -> Bool
is_all_ws = |bytes| List.is_empty(Cursor.skip_while(bytes, |k| k == Ws))

# A blank line keeps no indentation of its own: it is empty whether or not it
# spelled the prefix.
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
# is held apart from the rest: the closing indentation is that line, and there
# is no document in which it is absent.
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

# Splitting on newlines always yields a last line, and it is the closing
# indentation `dedent` measures against. Empty input included.
expect split_lines([]) == { content: [], last: [] }
expect split_lines("a\n  ".to_utf8()) == { content: [['a']], last: [' ', ' '] }

dedented : Str -> Refusal.Or(Str)
dedented = |body| {
	stripped = Multiline.dedent(body.to_utf8())?
	Ok(Str.from_utf8_lossy(stripped))
}

# The last line is the prefix, and it is not part of the value.
expect dedented("  a\n  b\n  ") == Ok("a\nb")
expect dedented("a\nb\n") == Ok("a\nb")

# A blank line needs no prefix and contributes none, so it survives as empty
# rather than as the whitespace it happened to hold.
expect dedented("  a\n\n  b\n  ") == Ok("a\n\nb")
expect dedented("  a\n \n  b\n  ") == Ok("a\n\nb")

# A line that does not carry the prefix has no dedent, and a last line that is
# not whitespace is not an indentation to measure against.
expect dedented(" a\n  ") == Err(Refused(MultilineIndentationMismatch))
expect dedented("  a\n  x") == Err(Refused(MultilineFinalLineNotBlank))

# No indentation at all is the prefix being empty, which every line carries.
expect dedented("a\n") == Ok("a")
expect dedented("") == Ok("")
