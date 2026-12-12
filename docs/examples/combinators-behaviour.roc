app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.Parser
# tag::backtrack[]
# Both alternatives start with "ab". When the first fails at "d", the
# second starts again from the beginning of the same input.
abc_or_abd : Parser(Parser.Utf8.Bytes, Str, _)
abc_or_abd = Parser.one_of([Parser.Utf8.string("abc"), Parser.Utf8.string("abd")])

## Retry the second alternative from the original input.
expect (abc_or_abd).parse_str("abd")? == "abd"
# end::backtrack[]

# tag::order[]
# The first alternative that succeeds wins, even if a later one would
# consume more input. Put the longer keyword first.
keyword_short_first : Parser(Parser.Utf8.Bytes, Str, _)
keyword_short_first = Parser.one_of([Parser.Utf8.string("in"), Parser.Utf8.string("int")])

keyword_long_first : Parser(Parser.Utf8.Bytes, Str, _)
keyword_long_first = Parser.one_of([Parser.Utf8.string("int"), Parser.Utf8.string("in")])

## The shorter keyword leaves a suffix.
expect (keyword_short_first).run_str("int")?.rest == "t"

## Trying the longer keyword first consumes the entire input.
expect (keyword_long_first).parse_str("int")? == "int"
# end::order[]

# tag::progress[]
# chomp_while always succeeds, possibly consuming nothing. `many` stops at
# the first element that makes no progress instead of looping forever.
runs : Parser(Parser.Utf8.Bytes, List(List(U8)), [])
runs = Parser.many(Parser.chomp_while(|b| b == 'a'))

## Stop repetition at the first unmatched byte.
expect (runs).run_str("aab")?.rest == "b"
# end::progress[]

# tag::many-backtracks[]
# A repeated element that fails part-way is not an error for `many`:
# repetition ends before that element, and its input is left unconsumed.
pair : Parser(Parser.Utf8.Bytes, U64, _)
pair = Parser.Utf8.digits({}).skip(Parser.Utf8.codeunit(';'))

## Leave an incomplete pair for the next parser.
expect (pair.many()).run_str("1;2;3x")?.rest == "3x"
# end::many-backtracks[]

# tag::flatten[]
# Validate a value and turn a rejection into a parse failure.
port : Parser(Parser.Utf8.Bytes, U64, _)
port =
	Parser.Utf8.digits({})
		.map(
			|n| if n <= 65535 {
				Ok(n)
			} else {
				Err(PortOutOfRange({ value: n, max: 65535 }))
			},
		)
		.flatten()

## Accept a port in range.
expect (port).parse_str("8080")? == 8080

## Report the rejected port and upper bound.
expect (port).parse_str("70000") == Err(ParseError(Parser.Diagnostic.{ problem: PortOutOfRange({ value: 70000, max: 65535 }), location: Text({ offset: 0, line: 1, column: 1 }), path: [] }))
# end::flatten[]

# tag::maybe[]
# An optional leading sign, then digits.
signed : Parser(Parser.Utf8.Bytes, I128, _)
signed =
	Parser.const(
		|sign| |n| {
			match sign {
				Ok(_) => -(n.to_i128())
				Err(Missing) => n.to_i128()
			}
		},
	)
		.keep(Parser.Utf8.codeunit('-').maybe())
		.keep(Parser.Utf8.digits({}))

## Apply the minus sign.
expect (signed).parse_str("-42")? == -42

## Accept a number without a sign.
expect (signed).parse_str("42")? == 42

## The largest unsigned magnitude also fits with either sign.
expect (signed).parse_str("-18446744073709551615")? == -18446744073709551615
# end::maybe[]

# tag::bytes[]
# Parsers read UTF-8 code units (bytes), not characters. "é" is two bytes.
## A byte parser can consume part of a UTF-8 character.
expect Parser.Utf8.any_codeunit({}).run("é".to_utf8())?.value == 0xC3

## A text runner requires a valid UTF-8 remainder.
expect Parser.Utf8.any_codeunit({}).run_str("é").is_err()

## A string parser consumes the entire character.
expect (Parser.Utf8.string("é")).parse_str("é")? == "é"
# end::bytes[]

main! = |_args| {
	Stdout.line!(Str.inspect((port).parse_str("70000")))
}
