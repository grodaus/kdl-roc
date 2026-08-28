# Where a scanner has got to, and the only thing that moves it. Its own module
# because how far one character advances is a single rule: CharKind says what a
# character is, Cursor reads that and hands back the position after it, so no
# caller ever holds a byte length. A position is the suffix of the input
# beginning at it, so any suffix is one and a scanner can start mid-document.
# Scan is declared here for the same reason: it is a Cursor and one other thing.

import CharKind
import Refusal

Cursor :: [].{
	# What every scanner answers with: the thing it read, and the Cursor after it.
	Scan(a) : Refusal.Or({ value : a, cursor : List(U8) })

	# Rewraps a Scan's payload, leaving the Cursor where it was.
	map : Scan(a), (a -> b) -> Scan(b)
	map = |scan, f| {
		found = scan?
		Ok({ value: f(found.value), cursor: found.cursor })
	}

	# The character at the cursor, the bytes spelling it, and the position after
	# it. At eof the cursor does not move.
	next : List(U8) -> { kind : CharKind.Kind, taken : List(U8), cursor : List(U8) }
	next = |bytes| {
		info = CharKind.scan(bytes)
		{
			kind: info.kind,
			taken: List.take_first(bytes, info.len),
			cursor: List.drop_first(bytes, info.len),
		}
	}

	# What the character at the cursor is, when where it ends does not matter.
	kind : List(U8) -> CharKind.Kind
	kind = |bytes| CharKind.scan(bytes).kind

	# Stops at the first character `wanted` refuses. Every predicate passed here
	# must refuse `Eof`, which is the character of width zero: one that accepted
	# it would not terminate.
	take_while : List(U8), (CharKind.Kind -> Bool) -> { taken : List(U8), cursor : List(U8) }
	take_while = |bytes, wanted| {
		step = next(bytes)
		if wanted(step.kind) {
			found = take_while(step.cursor, wanted)
			{ taken: List.concat(step.taken, found.taken), cursor: found.cursor }
		} else {
			{ taken: [], cursor: bytes }
		}
	}

	# `take_while` for a run nobody reads back.
	skip_while : List(U8), (CharKind.Kind -> Bool) -> List(U8)
	skip_while = |bytes, wanted| {
		step = next(bytes)
		if wanted(step.kind) {
			skip_while(step.cursor, wanted)
		} else {
			bytes
		}
	}

	starts_with : List(U8), List(U8) -> Bool
	starts_with = |bytes, prefix| List.len(bytes) >= List.len(prefix) and List.take_first(bytes, List.len(prefix)) == prefix
}

# A scanner can be started at any character, with no document around it: NBSP is
# one space two bytes wide, and what comes after it is the rest of the input.
expect Cursor.next("\u(a0)x".to_utf8()) == { kind: Ws, taken: [0xc2, 0xa0], cursor: ['x'] }

expect Cursor.take_while("\u(a0) x".to_utf8(), |k| k == Ws) == { taken: [0xc2, 0xa0, ' '], cursor: ['x'] }

# Eof is the character of width zero, and a run that reaches it stops there.
expect Cursor.skip_while(" ".to_utf8(), |k| k == Ws) == []

# `map` rewrites the payload and nothing else: the Cursor stays where the scan
# left it, and a Refusal passes through untouched.
read_one : Cursor.Scan(U8)
read_one = Ok({ value: 'a', cursor: ['b'] })

refused_one : Cursor.Scan(U8)
refused_one = Err(Refused(IdentifierExpected))

expect Cursor.map(read_one, |b| b + 1) == Ok({ value: 'b', cursor: ['b'] })
expect Cursor.map(refused_one, |b| b + 1) == refused_one
