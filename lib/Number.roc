# Reading a Number (CONTEXT.md, Language) out of a source text. Radix, sign,
# underscores, fraction and exponent are all spelling: what leaves here is the
# Body a Value carries.

import CharKind

Number :: [].{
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

	parse : List(U8) -> Try({ number : [Integer(I128), Decimal(Str), ..], rest : List(U8) }, [Invalid(Str), ..])
	parse = |bytes| {
		(negative, unsigned) = match bytes {
			['+', .. as more] => (Bool.False, more)
			['-', .. as more] => (Bool.True, more)
			_ => (Bool.False, bytes)
		}
		match unsigned {
			['0', 'x', .. as more] => parse_radix(more, 16, negative)
			['0', 'o', .. as more] => parse_radix(more, 8, negative)
			['0', 'b', .. as more] => parse_radix(more, 2, negative)
			_ => parse_decimal(unsigned, negative)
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

# Consumes digits and underscores for the given radix; the caller has already
# checked the first character is a valid, non-underscore digit.
take_radix_digits : List(U8), I128, I128 -> { value : I128, rest : List(U8) }
take_radix_digits = |bytes, radix, acc| match bytes {
	[b, .. as more] if valid_radix_digit(b, radix) => take_radix_digits(more, radix, acc * radix + CharKind.hex_value(b).to_i128())
	['_', .. as more] => take_radix_digits(more, radix, acc)
	_ => { value: acc, rest: bytes }
}

parse_radix : List(U8), I128, Bool -> Try({ number : [Integer(I128), Decimal(Str), ..], rest : List(U8) }, [Invalid(Str), ..])
parse_radix = |bytes, radix, negative| match bytes {
	[b, ..] if valid_radix_digit(b, radix) => {
		found = take_radix_digits(bytes, radix, 0)
		value = if negative {
			-found.value
		} else {
			found.value
		}
		rest = CharKind.finish_token(found.rest)?
		Ok({ number: Integer(value), rest: rest })
	}
	_ => Err(Invalid("expected a digit"))
}

# Consumes a run of digit/underscore characters, returning the digits
# (underscores dropped) as text, for use in the printed canonical form.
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

strip_leading_zeros : List(U8) -> List(U8)
strip_leading_zeros = |digits| match digits {
	['0', .. as more] if Bool.not(List.is_empty(more)) => strip_leading_zeros(more)
	_ => digits
}

parse_decimal : List(U8), Bool -> Try({ number : [Integer(I128), Decimal(Str), ..], rest : List(U8) }, [Invalid(Str), ..])
parse_decimal = |bytes, negative| {
	int_part = take_decimal_digits(bytes)
	if List.is_empty(int_part.digits) {
		Err(Invalid("expected a digit"))
	} else {
		match int_part.rest {
			['.', d, .. as more] if CharKind.is_digit(d) => {
				frac = take_decimal_digits(List.prepend(more, d))
				after_frac = frac.rest
				match after_frac {
					[e, .. as more2] if e == 'e' or e == 'E' => {
						exp = parse_exponent(more2)?
						rest = CharKind.finish_token(exp.rest)?
						text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}.${str_digits(frac.digits)}E${exp.text}"
						Ok({ number: Decimal(text), rest: rest })
					}
					_ => {
						rest = CharKind.finish_token(after_frac)?
						text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}.${str_digits(frac.digits)}"
						Ok({ number: Decimal(text), rest: rest })
					}
				}
			}
			['.', ..] => Err(Invalid("a fraction needs a digit after the decimal point"))
			[e, .. as more2] if e == 'e' or e == 'E' => {
				exp = parse_exponent(more2)?
				rest = CharKind.finish_token(exp.rest)?
				text = "${sign_text(negative)}${str_digits(strip_leading_zeros(int_part.digits))}E${exp.text}"
				Ok({ number: Decimal(text), rest: rest })
			}
			_ => {
				rest = CharKind.finish_token(int_part.rest)?
				digits = strip_leading_zeros(int_part.digits)
				value = List.fold(digits, 0, |acc, b| acc * 10 + (b - '0').to_i128())
				Ok({
					number: Integer(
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
		['+', .. as more] => (Bool.False, more)
		['-', .. as more] => (Bool.True, more)
		_ => (Bool.False, bytes)
	}
	digits = take_decimal_digits(after_sign)
	if List.is_empty(digits.digits) {
		Err(Invalid("expected exponent digits"))
	} else {
		# The exponent's sign is always shown, even when the source omitted a
		# `+`: the corpus prints `1e10` back as `1E+10`.
		sign = if neg {
			"-"
		} else {
			"+"
		}
		Ok({ text: "${sign}${str_digits(strip_leading_zeros(digits.digits))}", rest: digits.rest })
	}
}
