app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../package/main.roc",
}

import cli.OsStr
import cli.Stdout
import parser.Parser
main! : List(OsStr) => Try({}, _)
main! = |args| {
	input = args.first().map_ok(OsStr.display) ?? "AAAiBByAABBwBtCCCiAyArBBx"
	letters = (letter_parser.many()).parse_str(input)?
	count = letters.fold(0.U64, |total, letter| if (letter == A) total + 1 else total)
	Stdout.line!("I counted ${count.to_str()} letter A's!")
}

Letter : [A, B, C, Other]

letter_parser : Parser(List(U8), Letter, _)
letter_parser = Parser.Utf8.any_codeunit({}).map(
	|byte| match byte {
		'A' => A
		'B' => B
		'C' => C
		_ => Other
	},
)

## A single B byte parses as the B tag.
expect (letter_parser).parse_str("B")? == B

## A single letter requires at least one byte.
expect (letter_parser).parse_str("").is_err()

## Multiple bytes parse into their corresponding letter tags.
expect (letter_parser.many()).parse_str("BCXA")? == [B, C, Other, A]
