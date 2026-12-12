app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.CSV
import parser.Parser
import parser.Yaml

# tag::decode[]
# (a) Type-directed decoding: the record type is the whole specification.
Service : { name : Str, port : U64 }

decode_service : Str -> Try(Service, [InvalidJson(Str)])
decode_service = |json| Json.parse(json)

## Decode a service from JSON.
expect decode_service("{\"name\": \"web\", \"port\": 8080}")? == { name: "web", port: 8080 }

## Name the missing JSON field.
expect decode_service("{\"name\": \"web\"}") == Err(InvalidJson("Missing field: port"))
# end::decode[]

# tag::decode-formats[]
# roc-parser's CSV and Yaml modules are formats for the same mechanism.
Planet : { name : Str, moons : U64, rings : Try(Bool, [Missing]) }

planets : Str -> Try(List(Planet), [InvalidCsv(CSV.Error)])
planets = |text| CSV.decode_str(text, {})

## An absent optional column leaves the other fields intact.
expect planets("name,moons\nMars,2\n")? == [{ name: "Mars", moons: 2, rings: Err(Missing) }]

## A required column must be present.
expect planets("name\nMars\n").map_err(|InvalidCsv(error)| error.problem) == Err(MissingRequiredField("moons"))

service : Str -> Try(Service, [InvalidYaml(Yaml.Error)])
service = |text| Yaml.decode_str(text, {})

## Decode the same service from YAML.
expect service("name: web\nport: 8080\n")? == { name: "web", port: 8080 }

## Name the missing YAML key.
expect service("name: web\n").map_err(|InvalidYaml(error)| error.problem) == Err(MissingRequiredField("port"))
# end::decode-formats[]

# tag::tree[]
# (b) A ready-made format parser: read the whole tree, then decide what to
# do with each key, whatever keys the file happens to contain.
top_level_keys : Str -> Try(List(Str), [NotAMapping, InvalidYaml(Yaml.Error)])
top_level_keys = |text| {
	match Yaml.parse_str(text, {})? {
		Mapping(entries) => Ok(entries.map(|entry| entry.key))
		_ => Err(NotAMapping)
	}
}

## Preserve key order across different value types.
expect top_level_keys("name: web\nport: 8080\nextra: [1, 2]")? == ["name", "port", "extra"]

# The tree methods follow a path without a match per level.
port_of : Str -> Try(I64, [Missing, WrongType, InvalidYaml(Yaml.Error)])
port_of = |text| Yaml.parse_str(text, {})?.get_path(["server", "port"])?.as_i64()

## Read a nested port by path.
expect port_of("server:\n  port: 8080\n")? == 8080

## Report a missing nested key.
expect port_of("server: {}\n") == Err(Missing)
# end::tree[]

# tag::combinators[]
# (c) A parser of your own: a legacy "host:port" line, where the port must
# be digits and the grammar is yours to define.
Endpoint : { host : Str, port : U64 }

endpoint : Parser(Parser.Utf8.Bytes, Endpoint, _)
endpoint =
	Parser.const(|host| |port| { host, port })
		.keep(Parser.chomp_while(|b| b != ':').map(Str.from_utf8_lossy))
		.skip(Parser.Utf8.codeunit(':'))
		.keep(Parser.Utf8.digits({}))

## Separate the host from the numeric port.
expect (endpoint).parse_str("example.com:443")? == { host: "example.com", port: 443 }

## Reject a service name in place of a port.
expect (endpoint).parse_str("example.com:https").is_err()
# end::combinators[]

# tag::split[]
# (d) No parser at all: one separator and no nesting is a job for `Str`.
fields : Str -> List(Str)
fields = |line| line.split_on("\t")

## Split plain tab-separated text.
expect fields("a\tb\tc") == ["a", "b", "c"]
# end::split[]

main! = |_args| {
	Stdout.line!(Str.inspect(decode_service("{\"name\": \"web\", \"port\": 8080}")))?
	Stdout.line!(Str.inspect(planets("name,moons\nMars,2\n")))?
	Stdout.line!(Str.inspect(service("name: web\n")))?
	Stdout.line!(Str.inspect(top_level_keys("name: web\nport: 8080\nextra: [1, 2]")))?
	Stdout.line!(Str.inspect((endpoint).parse_str("example.com:443")))?
	Stdout.line!(Str.inspect(fields("a\tb\tc")))
}
