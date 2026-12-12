app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../package/main.roc",
}

import cli.OsStr
import cli.Stdout
import parser.Parser
main! : List(OsStr) => Try({}, _)
main! = |args| {
	input = args.first().map_ok(OsStr.display) ?? "1000\n2000\n3000\n\n4000\n\n5000\n6000\n\n"
	groups = (multiple_numbers.many()).parse_str(input)?
	Stdout.line!("The largest sum is ${largest(groups).to_str()}")
}

single_number : Parser(List(U8), U64, _)
single_number = Parser.Utf8.digits({}).skip(Parser.Utf8.string("\n"))

## A number parser consumes one newline-terminated number.
expect {
	actual = (single_number).parse_str("1000\n")?
	actual == 1000
}

multiple_numbers : Parser(List(U8), List(U64), _)
multiple_numbers = single_number.many().skip(Parser.Utf8.string("\n"))

## A list parser consumes numbers until the blank line terminator.
expect {
	actual = (multiple_numbers).parse_str("1000\n2000\n3000\n\n")?
	actual == [1000, 2000, 3000]
}

## A group of U64 values can exceed U64 even when every number fits.
largest : List(List(U64)) -> U128
largest = |groups| groups.fold(
	0.U128,
	|best, group| {
		total = group.fold(0.U128, |sum, number| sum + number.to_u128())
		U128.max(best, total)
	},
)

## Reject a group without its closing blank line.
expect (multiple_numbers).parse_str("42\n").is_err()

## Adding two large valid numbers keeps the exact sum.
expect largest([[U64.highest, 1]]) == 18446744073709551616

## The largest grouped total is selected from the parsed numbers.
expect largest([[1000, 2000, 3000], [4000], [5000, 6000]]) == 11_000
