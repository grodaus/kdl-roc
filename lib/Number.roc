# Reading a Number (CONTEXT.md, Language) out of a source text. Radix, sign,
# underscores, fraction and exponent are all spelling: what leaves here is the
# Body a Value carries.

import CharKind
import Cursor
import Refusal

Number :: [].{
	Sign : [Positive, Negative]

	Fraction : [NoFraction, Fraction(Str)]

	Exponent : [NoExponent, Exponent({ sign : Sign, digits : Str })]

	# The parts a finite Decimal is held as, named so that every signature
	# mentioning one spells it the same way.
	Parts : { sign : Sign, integer : Str, fraction : Fraction, exponent : Exponent }

	# A Decimal's parts, unspelled — how they read back is the Canonical form's
	# to decide. `#inf`, `#-inf` and `#nan` are keywords rather than numbers, so
	# `parse` never answers with them, but they land in the same Body slot.
	Decimal : [Finite(Parts), Infinite(Sign), NotANumber]

	# A number here, so a Value must be read as one rather than as a string.
	begins : List(U8) -> Bool
	begins = |bytes| match bytes {
		[b, ..] if CharKind.is_digit(b) => Bool.True
		[s, d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.True
		_ => Bool.False
	}

	# `.1` and `+.5`: a fraction with no integer digit before the point. The
	# spec disallows the spelling outright rather than reading it as a name.
	almost_begins : List(U8) -> Bool
	almost_begins = |bytes| match bytes {
		[s, '.', d, ..] if (s == '+' or s == '-') and CharKind.is_digit(d) => Bool.True
		['.', d, ..] if CharKind.is_digit(d) => Bool.True
		_ => Bool.False
	}

	parse : List(U8) -> Cursor.Scan([Integer(I128), Decimal(Decimal), ..])
	parse = |bytes| {
		(sign, unsigned) = match bytes {
			['+', .. as more] => (Positive, more)
			['-', .. as more] => (Negative, more)
			_ => (Positive, bytes)
		}
		match unsigned {
			['0', 'x', .. as more] => parse_radix(more, 16, sign)
			['0', 'o', .. as more] => parse_radix(more, 8, sign)
			['0', 'b', .. as more] => parse_radix(more, 2, sign)
			_ => parse_decimal(unsigned, sign)
		}
	}
}

valid_radix_digit : U8, I128 -> Bool
valid_radix_digit = |b, radix| match radix {
	2 => b == '0' or b == '1'
	8 => b >= '0' and b <= '7'
	16 => CharKind.is_hex_digit(b)
	_ => Bool.False
}

signed : I128, Number.Sign -> I128
signed = |magnitude, sign| match sign {
	Positive => magnitude
	Negative => -magnitude
}

# Consumes digits and underscores for the given radix; the caller has already
# checked the first character is a valid, non-underscore digit.
take_radix_digits : List(U8), I128, I128 -> { value : I128, cursor : List(U8) }
take_radix_digits = |bytes, radix, acc| match bytes {
	[b, .. as more] if valid_radix_digit(b, radix) => take_radix_digits(more, radix, acc * radix + CharKind.hex_value(b).to_i128())
	['_', .. as more] => take_radix_digits(more, radix, acc)
	_ => { value: acc, cursor: bytes }
}

parse_radix : List(U8), I128, Number.Sign -> Cursor.Scan([Integer(I128), Decimal(Number.Decimal), ..])
parse_radix = |bytes, radix, sign| match bytes {
	[b, ..] if valid_radix_digit(b, radix) => {
		found = take_radix_digits(bytes, radix, 0)
		cursor = CharKind.finish_token(found.cursor)?
		Ok({ value: Integer(signed(found.value, sign)), cursor: cursor })
	}
	_ => Err(Refused(RadixDigitExpected))
}

# Consumes a run of digit/underscore characters, returning the digits
# (underscores dropped) as text.
take_decimal_digits : List(U8) -> { digits : List(U8), cursor : List(U8) }
take_decimal_digits = |bytes| {
	go : List(U8), List(U8) -> { digits : List(U8), cursor : List(U8) }
	go = |acc, remaining| match remaining {
		[b, .. as more] if CharKind.is_digit(b) => go(List.append(acc, b), more)
		['_', .. as more] => go(acc, more)
		_ => { digits: acc, cursor: remaining }
	}
	go([], bytes)
}

parse_decimal : List(U8), Number.Sign -> Cursor.Scan([Integer(I128), Decimal(Number.Decimal), ..])
parse_decimal = |bytes, sign| {
	int_part = take_decimal_digits(bytes)
	# `begins` is what sends a text here, and it answers Bool.True only for a
	# digit or a sign then a digit; the radix prefixes leave before this.
	if List.is_empty(int_part.digits) {
		crash ("a decimal number with no digits, which `begins` should have refused to call this on")
	} else {
		integer = Str.from_utf8_lossy(int_part.digits)
		match int_part.cursor {
			['.', d, .. as more] => if CharKind.is_digit(d) {
				frac = take_decimal_digits(List.prepend(more, d))
				exp = parse_exponent(frac.cursor)?
				cursor = CharKind.finish_token(exp.cursor)?
				Ok({
					value: Decimal(
						Finite({
							sign: sign,
							integer: integer,
							fraction: Fraction(Str.from_utf8_lossy(frac.digits)),
							exponent: exp.value,
						}),
					),
					cursor: cursor,
				})
			} else {
				Err(Refused(FractionNeedsDigit))
			}
			['.', ..] => Err(Refused(FractionNeedsDigit))
			_ => {
				exp = parse_exponent(int_part.cursor)?
				cursor = CharKind.finish_token(exp.cursor)?
				match exp.value {
					# No point and no exponent: the digits are an exact integer.
					NoExponent => {
						magnitude = List.fold(int_part.digits, 0, |acc, b| acc * 10 + (b - '0').to_i128())
						Ok({ value: Integer(signed(magnitude, sign)), cursor: cursor })
					}
					Exponent(_) =>
						Ok({
							value: Decimal(
								Finite({
									sign: sign,
									integer: integer,
									fraction: NoFraction,
									exponent: exp.value,
								}),
							),
							cursor: cursor,
						})
					}
			}
		}
	}
}

parse_exponent : List(U8) -> Cursor.Scan(Number.Exponent)
parse_exponent = |bytes| match bytes {
	[e, .. as more] if e == 'e' or e == 'E' => {
		(sign, after_sign) = match more {
			['+', .. as rest] => (Positive, rest)
			['-', .. as rest] => (Negative, rest)
			_ => (Positive, more)
		}
		found = take_decimal_digits(after_sign)
		if List.is_empty(found.digits) {
			Err(Refused(ExponentNeedsDigit))
		} else {
			Ok({ value: Exponent({ sign: sign, digits: Str.from_utf8_lossy(found.digits) }), cursor: found.cursor })
		}
	}
	_ => Ok({ value: NoExponent, cursor: bytes })
}

finite : Number.Sign, Str, Number.Fraction, Number.Exponent -> Number.Decimal
finite = |sign, integer, fraction, exponent| Finite({ sign: sign, integer: integer, fraction: fraction, exponent: exponent })

# What sends a text here: a digit, or a sign and a digit. A leading point is
# `almost_begins` instead — a spelling to refuse rather than a name to read.
expect Number.begins("7".to_utf8())
expect Number.begins("+7".to_utf8())
expect Number.begins("-0x1".to_utf8())
expect Bool.not(Number.begins("+a".to_utf8()))
expect Bool.not(Number.begins(".5".to_utf8()))
expect Number.almost_begins(".5".to_utf8())
expect Number.almost_begins("-.5".to_utf8())
expect Bool.not(Number.almost_begins("-1.5".to_utf8()))

# Each radix, with the sign belonging to the number rather than to the digits.
expect Number.parse("0xff".to_utf8()) == Ok({ value: Integer(255), cursor: [] })
expect Number.parse("0o17".to_utf8()) == Ok({ value: Integer(15), cursor: [] })
expect Number.parse("0b1010".to_utf8()) == Ok({ value: Integer(10), cursor: [] })
expect Number.parse("-0xFF".to_utf8()) == Ok({ value: Integer(-255), cursor: [] })
expect Number.parse("+0b11".to_utf8()) == Ok({ value: Integer(3), cursor: [] })

# Underscores separate digits and are no part of the value.
expect Number.parse("1_000".to_utf8()) == Ok({ value: Integer(1000), cursor: [] })
expect Number.parse("0xdead_beef".to_utf8()) == Ok({ value: Integer(3735928559), cursor: [] })
expect Number.parse("1_0.0_1e1_2".to_utf8())
	==
	Ok({ value: Decimal(finite(Positive, "10", Fraction("01"), Exponent({ sign: Positive, digits: "12" }))), cursor: [] })

# No point and no exponent is an exact Integer; either one makes a Decimal, held
# as its parts, so a thousand-digit exponent costs nothing.
expect Number.parse("1.5".to_utf8()) == Ok({ value: Decimal(finite(Positive, "1", Fraction("5"), NoExponent)), cursor: [] })
expect Number.parse("1e2".to_utf8())
	==
	Ok({ value: Decimal(finite(Positive, "1", NoFraction, Exponent({ sign: Positive, digits: "2" }))), cursor: [] })
expect Number.parse("-1.0E-3".to_utf8())
	==
	Ok({ value: Decimal(finite(Negative, "1", Fraction("0"), Exponent({ sign: Negative, digits: "3" }))), cursor: [] })
expect Number.parse("1.23E+1000".to_utf8())
	==
	Ok({ value: Decimal(finite(Positive, "1", Fraction("23"), Exponent({ sign: Positive, digits: "1000" }))), cursor: [] })

# The cursor stops after the number, at the character that ended it.
expect Number.parse("12 x".to_utf8()) == Ok({ value: Integer(12), cursor: [' ', 'x'] })
expect Number.parse("12;".to_utf8()) == Ok({ value: Integer(12), cursor: [';'] })

# The spellings a number refuses. An underscore may separate digits but cannot
# stand in for the first one.
expect Number.parse("0x".to_utf8()) == Err(Refused(RadixDigitExpected))
expect Number.parse("0b2".to_utf8()) == Err(Refused(RadixDigitExpected))
expect Number.parse("0o8".to_utf8()) == Err(Refused(RadixDigitExpected))
expect Number.parse("0x_1".to_utf8()) == Err(Refused(RadixDigitExpected))
expect Number.parse("1.".to_utf8()) == Err(Refused(FractionNeedsDigit))
expect Number.parse("1.x".to_utf8()) == Err(Refused(FractionNeedsDigit))
expect Number.parse("1e".to_utf8()) == Err(Refused(ExponentNeedsDigit))
expect Number.parse("1e+".to_utf8()) == Err(Refused(ExponentNeedsDigit))
expect Number.parse("1abc".to_utf8()) == Err(Refused(UnexpectedCharacterAfterToken))
expect Number.parse("0x1g".to_utf8()) == Err(Refused(UnexpectedCharacterAfterToken))
