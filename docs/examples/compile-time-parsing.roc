app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.CSV
import parser.Parser
import parser.RocSyntax
import parser.Yaml

# tag::imported[]
import "assets/compile-time-settings.yaml" as settings_text : Str

Config : { name : Str, port : U16 }

config : Config
config = Parser.Quotation.require(
	Yaml.validate_as({
		source: settings_text,
		name: "compile-time-settings.yaml",
		unknown_keys: Reject,
	}),
)

# end::imported[]

# tag::quoted[]
Person : { name : Str, age : U8 }

people : CSV.Decoded(Person)
people =
	\\name,age
	\\Ada,36

table : CSV
table =
	\\name,age
	\\Ada,36

# end::quoted[]

# tag::configured[]
answer = Parser.Quotation.require(
	Yaml.validate({
		source: "answer: yes",
		lints: { legacy_booleans: False },
	}),
)

# end::configured[]

# tag::custom[]
Count := { value : U64 }.{
	from_quote : Str -> Try(Count, [BadQuotedBytes(Str)])
	from_quote = |source| Parser.Quotation.check({ parser: Parser.Utf8.digits({}), source }).map_ok(|value| Count.{ value })
}

count : Count
count = "42"
# end::custom[]

import "assets/compile-time-source.roc" as source_text : Str
parsed_source = Parser.Quotation.require(RocSyntax.validate({ source: source_text, name: "compile-time-source.roc" }))

main! = |_args| {
	person = people.value.first()?
	Stdout.line!("${config.name} on port ${config.port.to_str()}")?
	Stdout.line!("${person.name} is ${person.age.to_str()}")?
	Stdout.line!("${table.records.len().to_str()} CSV records")?
	Stdout.line!("${count.value.to_str()} from custom parser")?
	Ok({})
}

## Disabling the legacy-boolean lint preserves the plain scalar as text.
expect answer.get("answer")? == Text("yes")

## The imported Roc file parses completely.
expect parsed_source.consumed
