# Reading a Number (CONTEXT.md, Language) out of a source text. Radix, sign,
# underscores, fraction and exponent are all spelling: what leaves here is the
# Body a Value carries.

import CharKind
import Refusal

Number :: [].{
	Sign : [Positive, Negative]

	# A Decimal's parts, unspelled — how they read back is the Canonical form's
	# to decide. `#inf`, `#-inf` and `#nan` are keywords rather than numbers, so
	# `parse` never answers with them, but they land in the same Body slot.
	Decimal : [
		Finite(
			{
				sign : Sign,
				integer : Str,
				fraction : [NoFraction, Fraction(Str)],
				exponent : [NoExponent, Exponent({ sign : Sign, digits : Str })],
			},
		),
		Infinite(Sign),
		NotANumber,
	]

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

	parse : List(U8) -> Try({ number : [Integer(I128), Decimal(Decimal), ..], rest : List(U8) }, [Refused(Refusal.Refusal), ..])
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
take_radix_digits : List(U8), I128, I128 -> { value : I128, rest : List(U8) }
take_radix_digits = |bytes, radix, acc| match bytes {
	[b, .. as more] if valid_radix_digit(b, radix) => take_radix_digits(more, radix, acc * radix + CharKind.hex_value(b).to_i128())
	['_', .. as more] => take_radix_digits(more, radix, acc)
	_ => { value: acc, rest: bytes }
}

parse_radix : List(U8), I128, Number.Sign -> Try({ number : [Integer(I128), Decimal(Number.Decimal), ..], rest : List(U8) }, [Refused(Refusal.Refusal), ..])
parse_radix = |bytes, radix, sign| match bytes {
	[b, ..] if valid_radix_digit(b, radix) => {
		found = take_radix_digits(bytes, radix, 0)
		rest = CharKind.finish_token(found.rest)?
		Ok({ number: Integer(signed(found.value, sign)), rest: rest })
	}
	_ => Err(Refused(RadixDigitExpected))
}

# Consumes a run of digit/underscore characters, returning the digits
# (underscores dropped) as text.
take_decimal_digits : List(U8) -> { digits : List(U8), rest : List(U8) }
take_decimal_digits = |bytes| {
	go : List(U8), List(U8) -> { digits : List(U8), rest : List(U8) }
	go = |acc, remaining| match remaining {
		[b, .. as more] if CharKind.is_digit(b) => go(List.append(acc, b), more)
		['_', .. as more] => go(acc, more)
		_ => { digits: acc, rest: remaining }
	}
	go([], bytes)
}

parse_decimal : List(U8), Number.Sign -> Try({ number : [Integer(I128), Decimal(Number.Decimal), ..], rest : List(U8) }, [Refused(Refusal.Refusal), ..])
parse_decimal = |bytes, sign| {
	int_part = take_decimal_digits(bytes)
	# `begins` is what sends a text here, and it answers Bool.True only for a
	# digit or a sign then a digit; the radix prefixes leave before this.
	if List.is_empty(int_part.digits) {
		crash("a decimal number with no digits, which `begins` should have refused to call this on")
	} else {
		integer = Str.from_utf8_lossy(int_part.digits)
		match int_part.rest {
			['.', d, .. as more] => if CharKind.is_digit(d) {
				frac = take_decimal_digits(List.prepend(more, d))
				exp = parse_exponent(frac.rest)?
				rest = CharKind.finish_token(exp.rest)?
				Ok({
					number: Decimal(
						Finite({
							sign: sign,
							integer: integer,
							fraction: Fraction(Str.from_utf8_lossy(frac.digits)),
							exponent: exp.exponent,
						}),
					),
					rest: rest,
				})
			} else {
				Err(Refused(FractionNeedsDigit))
			}
			['.', ..] => Err(Refused(FractionNeedsDigit))
			_ => {
				exp = parse_exponent(int_part.rest)?
				rest = CharKind.finish_token(exp.rest)?
				match exp.exponent {
					# No point and no exponent: the digits are an exact integer.
					NoExponent => {
						magnitude = List.fold(int_part.digits, 0, |acc, b| acc * 10 + (b - '0').to_i128())
						Ok({ number: Integer(signed(magnitude, sign)), rest: rest })
					}
					Exponent(_) =>
						Ok({
							number: Decimal(
								Finite({
									sign: sign,
									integer: integer,
									fraction: NoFraction,
									exponent: exp.exponent,
								}),
							),
							rest: rest,
						})
				}
			}
		}
	}
}

parse_exponent : List(U8) -> Try({ exponent : [NoExponent, Exponent({ sign : Number.Sign, digits : Str })], rest : List(U8) }, [Refused(Refusal.Refusal), ..])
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
			Ok({ exponent: Exponent({ sign: sign, digits: Str.from_utf8_lossy(found.digits) }), rest: found.rest })
		}
	}
	_ => Ok({ exponent: NoExponent, rest: bytes })
}
