app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}

import cli.Stdout
import parser.CSV
import parser.HTTP
import parser.JsonValue
import parser.Markdown
import parser.Parser
import parser.Xml
import parser.Yaml

# tag::entry-points[]
# Parser and Parser.Utf8: build a parser from combinators, run it on a Str.
pair : Parser(Parser.Utf8.Bytes, (U64, U64), _)
pair =
	Parser.const(|a| |b| (a, b))
		.keep(Parser.Utf8.digits({}))
		.skip(Parser.Utf8.codeunit(','))
		.keep(Parser.Utf8.digits({}))

# CSV: decode each row into a record type the compiler infers from use.
people : Str -> Try(List({ name : Str, age : U64 }), [InvalidCsv(CSV.Error)])
people = |text| CSV.decode_str(text, {})

# HTTP: require exactly one message. The complete-input parser rejects trailing bytes.
http_target : Str -> Str
http_target = |text| {
	match HTTP.Request.parse_bytes(text.to_utf8(), {}) {
		Ok(request) => request.target
		Err(InvalidHttp(e)) => "invalid request at ${Str.inspect(e.location)}"
	}
}

# Xml and Yaml: whole-document functions that report line and column.
xml_root : Str -> Str
xml_root = |text| {
	match Xml.parse_str(text, {}) {
		Ok(doc) => Str.inspect(doc.root)
		Err(InvalidXml(e)) => "${Str.inspect(e.location)}: ${Str.inspect(e.problem)}"
	}
}

yaml_value : Str -> Str
yaml_value = |text| {
	match Yaml.parse_str(text, {}) {
		Ok(value) => value.to_inspect()
		Err(InvalidYaml(e)) => "${Str.inspect(e.location)}: ${Str.inspect(e.problem)}"
	}
}

# Yaml can also decode straight into a record.
config : Str -> Try({ title : Str, draft : Bool }, [InvalidYaml(Yaml.Error)])
config = |text| Yaml.decode_str(text, {})

# JsonValue: a lossless tree; numbers keep their text, and it writes JSON too.
json_sorted : Str -> Str
json_sorted = |text| {
	match JsonValue.parse_str(text, {}) {
		Ok(value) => value.encode({ sort_keys: True }).map_ok(Str.from_utf8_lossy) ?? "not writable"
		Err(InvalidJsonValue(e)) => "${Str.inspect(e.location)}: ${Str.inspect(e.problem)}"
	}
}

# Markdown: parsing never fails, so `parse_str` returns the blocks directly.
markdown_blocks : Str -> Str
markdown_blocks = |text| Str.join_with(Markdown.parse_str(text, {}).map(Str.inspect), "\n")

# end::entry-points[]

main! = |_args| {
	Stdout.line!(Str.inspect((pair).parse_str("3,4")))?
	Stdout.line!(Str.inspect(people("name,age\nAda,36\nAlan,41\n")))?
	Stdout.line!(http_target("GET /index.html HTTP/1.1\r\nHost: example.com\r\n\r\n"))?
	Stdout.line!(xml_root("<greeting lang=\"en\">hi</greeting>"))?
	Stdout.line!(xml_root("<a><b></a>"))?
	Stdout.line!(yaml_value("title: Notes\ndraft: false\n"))?
	Stdout.line!(Str.inspect(config("title: Notes\ndraft: false\n")))?
	Stdout.line!(json_sorted("{\"version\": 2.10, \"name\": \"web\"}"))?
	Stdout.line!(markdown_blocks("# Title\n\nSome *text*.\n"))?
	Ok({})
}
