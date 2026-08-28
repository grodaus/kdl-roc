# The spec's two whitespace positions (CONTEXT.md, Node space and Line space)
# and the one skipper that reads either. Its own module because the positions
# differ only in what they swallow: a caller names the position it stands in,
# and how a comment nests, how an Escline joins, and where a Refusal comes from
# are each written once.

import Cursor
import Refusal

Space :: [].{
	# Node space separates a Node's parts; Line space separates Nodes.
	Position : [NodeSpace, LineSpace]

	# Everything the position swallows, up to the first character it does not.
	skip : List(U8), Space.Position -> Refusal.Or(List(U8))
	skip = |bytes, position| skip_run(bytes, run_at(position))

	# Past a `//` comment, through the newline that ends it (or eof), which is
	# part of the comment itself. `bytes` starts with `//`, and nothing here can
	# fail: an unterminated line comment is a line comment.
	skip_line_comment : List(U8) -> List(U8)
	skip_line_comment = |bytes| {
		go : List(U8) -> List(U8)
		go = |rest| match rest {
			[] => []
			['\r', '\n', .. as more] => more
			['\n', .. as more] | [0x0b, .. as more] | [0x0c, .. as more] | ['\r', .. as more] => more
			[_, .. as more] => go(more)
		}
		go(List.drop_first(bytes, 2))
	}
}

# A run of space, held as what it takes beyond a space and a nested block
# comment, which all three of the grammar's runs take. This record is the whole
# difference between the three.
Run : { newline : Bool, line_comment : Bool, escline : Bool }

# ws := unicode-space | multi-line-comment
#
# The one run that is not a position a parser stands in: it is reachable only
# from inside an Escline, whose tail holds no second Escline.
ws : Run
ws = { newline: Bool.False, line_comment: Bool.False, escline: Bool.False }

# node-space := ws* escline ws* | ws+
# line-space := node-space | newline | single-line-comment
run_at : Space.Position -> Run
run_at = |position| match position {
	NodeSpace => { newline: Bool.False, line_comment: Bool.False, escline: Bool.True }
	LineSpace => { newline: Bool.True, line_comment: Bool.True, escline: Bool.True }
}

skip_run : List(U8), Run -> Refusal.Or(List(U8))
skip_run = |bytes, run| {
	after_ws = Cursor.skip_while(bytes, |k| k == Ws or (run.newline and k == Nl))
	match after_ws {
		['/', '*', ..] => {
			rest = skip_block_comment(after_ws)?
			skip_run(rest, run)
		}
		['/', '/', ..] =>
			if run.line_comment {
				skip_run(Space.skip_line_comment(after_ws), run)
			} else {
				Ok(after_ws)
			}
		['\\', ..] =>
			if run.escline {
				rest = skip_escline(after_ws)?
				skip_run(rest, run)
			} else {
				Ok(after_ws)
			}
		_ => Ok(after_ws)
	}
}

# escline := '\' ws* (single-line-comment | newline | eof); bytes starts with '\'.
skip_escline : List(U8) -> Refusal.Or(List(U8))
skip_escline = |bytes| {
	after_ws = skip_run(List.drop_first(bytes, 1), ws)?
	match after_ws {
		[] => Ok([])
		['/', '/', ..] => Ok(Space.skip_line_comment(after_ws))
		_ => {
			step = Cursor.next(after_ws)
			match step.kind {
				Nl => Ok(step.cursor)
				_ => Err(Refused(EsclineNeedsLineEnd))
			}
		}
	}
}

# bytes starts with `/*`; comments nest, so track a depth.
skip_block_comment : List(U8) -> Refusal.Or(List(U8))
skip_block_comment = |bytes| {
	go : List(U8), U64 -> Refusal.Or(List(U8))
	go = |rest, depth| match rest {
		[] => Err(Refused(UnterminatedBlockComment))
		['*', '/', .. as more] => if depth == 1 {
			Ok(more)
		} else {
			go(more, depth - 1)
		}
		['/', '*', .. as more] => go(more, depth + 1)
		[_, .. as more] => go(more, depth)
	}
	go(List.drop_first(bytes, 2), 1)
}

# ---------------------------------------------------------------
# What each position swallows, against what it stops at. A skipper is started
# mid-document throughout, so an expect here is one too: what it names is the
# text left standing, or the Refusal instead of one.
# ---------------------------------------------------------------

skipped : Str, Space.Position -> Refusal.Or(Str)
skipped = |source, position| {
	rest = Space.skip(source.to_utf8(), position)?
	Ok(Str.from_utf8_lossy(rest))
}

# A bare newline is where the two positions part: Node space stops at one, Line
# space reads through it.
expect skipped("  \n  x", NodeSpace) == Ok("\n  x")
expect skipped("  \n  x", LineSpace) == Ok("x")

# A line comment ends at its own newline, so only Line space may hold one.
expect skipped("// c\nx", LineSpace) == Ok("x")
expect skipped("// c\nx", NodeSpace) == Ok("// c\nx")

# A block comment is space to both, nests, and does not end at the first `*/`.
expect skipped("/* a /* b */ c */x", NodeSpace) == Ok("x")
expect skipped("/* a /* b */ c */x", LineSpace) == Ok("x")
expect skipped("/* a /* b */x", NodeSpace) == Err(Refused(UnterminatedBlockComment))

# An Escline joins the next line to this one, so both positions take it and
# what follows the newline is more of the same run.
expect skipped("\\\n  x", NodeSpace) == Ok("x")
expect skipped("\\\r\n  x", LineSpace) == Ok("x")

# Its tail is `ws*`: spaces and block comments reach the newline, a line comment
# stands in for it, and eof ends the document.
expect skipped("\\ /* c */ \nx", NodeSpace) == Ok("x")
expect skipped("\\ // c\nx", NodeSpace) == Ok("x")
expect skipped("\\", NodeSpace) == Ok("")

# Anything else after the `\` is not a line end, at either position.
expect skipped("\\ x\n", NodeSpace) == Err(Refused(EsclineNeedsLineEnd))
expect skipped("\\ x\n", LineSpace) == Err(Refused(EsclineNeedsLineEnd))

# A `\` inside an Escline's tail is not a second Escline: `ws*` ends there, and
# the `\` is the character that is not a line end.
expect skipped("\\ \\\n\n", NodeSpace) == Err(Refused(EsclineNeedsLineEnd))

# Neither position moves when the first character is not space.
expect skipped("x  ", NodeSpace) == Ok("x  ")
expect skipped("", LineSpace) == Ok("")

# A line comment runs to the newline that ends it, and an unterminated one runs
# to eof.
expect Space.skip_line_comment("// c\nx".to_utf8()) == "x".to_utf8()
expect Space.skip_line_comment("// c".to_utf8()) == "".to_utf8()
