app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.29.0/9WyaGWRAjfxQYBS6Q1BkXR3F1mauDvLUzQDaQmLVAWWC.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.Parser
# tag::types[]
Level : [Info, Warn, Error]

Time : { hour : U64, minute : U64 }

Entry : { time : Time, level : Level, message : Str }

# end::types[]

# tag::pieces[]
two_digits : Parser(Parser.Utf8.Bytes, U64, _)
two_digits =
	Parser.const(|tens| |ones| tens * 10 + ones)
		.keep(Parser.Utf8.digit({}))
		.keep(Parser.Utf8.digit({}))

time : Parser(Parser.Utf8.Bytes, Time, _)
time =
	Parser.const(|hour| |minute| { hour, minute })
		.keep(two_digits)
		.skip(Parser.Utf8.codeunit(':'))
		.keep(two_digits)
		.map(
			|t| if t.hour < 24 and t.minute < 60 {
				Ok(t)
			} else {
				Err(NoSuchTime)
			},
		)
		.flatten()

level : Parser(Parser.Utf8.Bytes, Level, _)
level =
	Parser.one_of([
		Parser.const(Info).skip(Parser.Utf8.string("INFO")),
		Parser.const(Warn).skip(Parser.Utf8.string("WARN")),
		Parser.const(Error).skip(Parser.Utf8.string("ERROR")),
	])

message : Parser(Parser.Utf8.Bytes, Str, _)
message = Parser.Utf8.rest_str({})

# end::pieces[]

# tag::entry[]
entry : Parser(Parser.Utf8.Bytes, Entry, _)
entry =
	Parser.const(|t| |l| |m| { time: t, level: l, message: m })
		.keep(time)
		.skip(Parser.Utf8.codeunit(' '))
		.keep(level)
		.skip(Parser.Utf8.codeunit(' '))
		.keep(message)
# end::entry[]

# tag::tests[]
## Parse a zero-padded time.
expect (time).parse_str("09:05")? == { hour: 9, minute: 5 }

## Reject the hour 24 at the start of the time.
expect (time).parse_str("24:00") == Err(ParseError(Parser.Diagnostic.{ problem: NoSuchTime, location: Text({ offset: 0, line: 1, column: 1 }), path: [] }))

## Recognise the warning level.
expect (level).parse_str("WARN")? == Warn

## Keep the entire message including spaces.
expect
	(entry).parse_str("12:30 WARN disk almost full")
		== Ok({ time: { hour: 12, minute: 30 }, level: Warn, message: "disk almost full" })

## Reject an unsupported log level.
expect (entry).parse_str("12:30 DEBUG hello").is_err()
# end::tests[]

# tag::file[]
Problem : { line : U64, problem : Parser.Problem(Parser.Utf8.ByteProblem([NoSuchTime])) }

parse_log : Str -> Try(List(Entry), Problem)
parse_log = |text| {
	var $entries = []
	var $number = 0
	for line in text.split_on("\n") {
		$number = $number + 1
		match (entry).parse_str(line) {
			_ if line.is_empty() => {}
			Ok(e) => {
				$entries = $entries.append(e)
			}
			Err(ParseError({ problem, .. })) => return Err({ line: $number, problem })
		}
	}
	Ok($entries)
}

# end::file[]

# tag::main[]
level_name : Level -> Str
level_name = |l| {
	match l {
		Info => "info"
		Warn => "warning"
		Error => "error"
	}
}

summary : Str -> Str
summary = |text| {
	match parse_log(text) {
		Ok(entries) =>
			Str.join_with(entries.map(|e| "${level_name(e.level)} at ${e.time.hour.to_str()}h: ${e.message}"), "\n")
		Err({ line, problem }) => "line ${line.to_str()}: ${Str.inspect(problem)}"
	}
}

main! = |_args| {
	Stdout.line!(summary("08:00 INFO started\n12:30 WARN disk almost full\n"))?
	Stdout.line!(summary("08:00 INFO started\n\n25:00 ERROR late\n"))
}
# end::main[]
