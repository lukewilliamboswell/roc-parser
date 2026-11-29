app [target] {
	parser: "../../package/main.roc",
	star: platform "../../../roc-fuzz/platform/main.roc",
}

import star.Bench
import star.Star
import parser.AsciiDoc
import parser.CSV
import parser.HTTP
import parser.Html
import parser.JsonValue
import parser.Markdown
import parser.OFX
import parser.QIF
import parser.RocSyntax
import parser.Xml
import parser.Yaml
import "../corpus/samples/sbom-cyclonedx.json" as sample_json : Str
import "../corpus/samples/orders-export.csv" as sample_csv : Str
import "../corpus/samples/github-actions.yaml" as sample_yaml : Str
import "../corpus/samples/logo.svg" as sample_svg : Str
import "../corpus/samples/project-readme.md" as sample_markdown : Str
import "../corpus/samples/bank-statement.ofx" as sample_ofx : Str
import "../corpus/samples/bank-statement.qif" as sample_qif : Str

## roc-star workloads for the format parsers. Each sized workload builds one
## document shape at doubling sizes, among them the adversarial shapes
## scripts/bench.py keeps as fixed `pathological` documents; each scenario
## parses one of the sample documents in bench/corpus/samples. Every run
## parses a complete document with default options unless a limit has to be
## raised for the shape. See docs/benchmarks.adoc.
target = Star.suite([
	# JSON
	Bench.workload({ name: "json long array", sizes: [2048, 4096, 8192, 16384, 32768], setup: json_array, run: |text| JsonValue.parse_str(text, {}) }),
	Bench.workload({ name: "json many keys", sizes: [1024, 2048, 4096, 8192, 16384], setup: json_keys, run: |text| JsonValue.parse_str(text, {}) }),
	Bench.workload({ name: "json deep nesting", sizes: [128, 256, 512, 1024, 2048], setup: json_nested, run: |text| JsonValue.parse_str(text, { max_depth: 4096 }) }),
	Bench.workload({ name: "json escaped string", sizes: [2048, 4096, 8192, 16384, 32768], setup: json_escapes, run: |text| JsonValue.parse_str(text, {}) }),
	# CSV
	Bench.workload({ name: "csv rows", sizes: [512, 1024, 2048, 4096, 8192], setup: csv_rows, run: |text| CSV.parse_string_records(text, {}) }),
	Bench.workload({ name: "csv wide row", sizes: [1024, 2048, 4096, 8192, 16384], setup: csv_wide, run: |text| CSV.parse_string_records(text, {}) }),
	Bench.workload({ name: "csv escaped quotes", sizes: [4096, 8192, 16384, 32768, 65536], setup: csv_quotes, run: |text| CSV.parse_string_records(text, {}) }),
	# XML
	Bench.workload({ name: "xml flat children", sizes: [512, 1024, 2048, 4096, 8192], setup: xml_flat, run: |text| Xml.parse_str(text, {}) }),
	Bench.workload({ name: "xml deep nesting", sizes: [256, 512, 1024, 2048, 4096], setup: xml_nested, run: |text| Xml.parse_str(text, {}) }),
	Bench.workload({ name: "xml many attributes", sizes: [256, 512, 1024, 2048, 4096], setup: xml_attributes, run: |text| Xml.parse_str(text, {}) }),
	Bench.workload({ name: "xml entities", sizes: [1024, 2048, 4096, 8192, 16384], setup: xml_entities, run: |text| Xml.parse_str(text, {}) }),
	Bench.workload({ name: "xml namespaced children", sizes: [256, 512, 1024, 2048, 4096], setup: xml_namespaced, run: |text| Xml.Namespaced.parse_str(text, {}) }),
	# YAML
	Bench.workload({ name: "yaml block mapping", sizes: [256, 512, 1024, 2048, 4096], setup: yaml_mapping, run: |text| Yaml.parse_str(text, {}) }),
	# Nesting stops at depth 100. The document grows as the square of the
	# depth, since each level indents further.
	Bench.workload({ name: "yaml nested mapping", sizes: [12, 24, 48, 96], setup: yaml_nested, run: |text| Yaml.parse_str(text, {}) }),
	Bench.workload({ name: "yaml nested sequences", sizes: [12, 24, 48, 96], setup: yaml_sequences, run: |text| Yaml.parse_str(text, {}) }),
	Bench.workload({ name: "yaml flow sequence", sizes: [1024, 2048, 4096, 8192, 16384], setup: yaml_flow, run: |text| Yaml.parse_str(text, {}) }),
	Bench.workload({ name: "yaml block scalars", sizes: [256, 512, 1024, 2048, 4096], setup: yaml_scalars, run: |text| Yaml.parse_str(text, {}) }),
	# Markdown
	Bench.workload({ name: "markdown paragraphs", sizes: [128, 256, 512, 1024, 2048], setup: markdown_paragraphs, run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown unclosed emphasis", sizes: [1024, 2048, 4096, 8192, 16384], setup: |n| "${Str.repeat("*a ", n)}\n", run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown nested brackets", sizes: [512, 1024, 2048, 4096, 8192], setup: |n| "${Str.repeat("[", n)}a${Str.repeat("]", n)}\n", run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown deep blockquote", sizes: [64, 128, 256, 512, 1024], setup: |n| "${Str.repeat(">", n)} a\n", run: |text| Markdown.parse_str(text, {}) }),
	# Each level indents two more spaces, so the bytes grow as the square of the depth.
	Bench.workload({ name: "markdown nested lists", sizes: [16, 32, 64, 128, 256], setup: markdown_lists, run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown reference links", sizes: [128, 256, 512, 1024, 2048], setup: markdown_references, run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown definitions in one paragraph", sizes: [128, 256, 512, 1024, 2048], setup: |n| pieces(n, "", |i| "[r${i.to_str()}]: /u${i.to_str()}\n"), run: |text| Markdown.parse_str(text, {}) }),
	Bench.workload({ name: "markdown backtick runs", sizes: [512, 1024, 2048, 4096, 8192], setup: |n| "${Str.repeat("`a``", n)}\n", run: |text| Markdown.parse_str(text, {}) }),
	# HTTP
	Bench.workload({ name: "http many headers", sizes: [64, 128, 256, 512, 1024], setup: http_headers, run: |bytes| HTTP.Request.parse_bytes(bytes, {}) }),
	Bench.workload({ name: "http tiny chunks", sizes: [1024, 2048, 4096, 8192, 16384], setup: http_chunks, run: |bytes| HTTP.Response.parse_bytes(bytes, {}) }),
	# Banking
	Bench.workload({ name: "qif long memo", sizes: [8192, 16384, 32768, 65536, 131072], setup: |n| "!Type:Bank\nD27/08/2026\nT1\nM${Str.repeat("a", n)}\n^\n", run: |text| QIF.parse_str(text, {}) }),
	Bench.workload({ name: "qif transactions", sizes: [256, 512, 1024, 2048, 4096], setup: qif_transactions, run: |text| QIF.parse_str(text, {}) }),
	Bench.workload({ name: "ofx transactions", sizes: [128, 256, 512, 1024, 2048], setup: ofx_transactions, run: |text| OFX.parse_str(text, {}) }),
	# Roc, AsciiDoc and HTML
	Bench.workload({ name: "roc definitions", sizes: [128, 256, 512, 1024, 2048], setup: roc_definitions, run: |text| RocSyntax.parse_str(text, {}) }),
	Bench.workload({ name: "asciidoc sections", sizes: [64, 128, 256, 512, 1024], setup: asciidoc_sections, run: |text| AsciiDoc.parse_str(text, {}) }),
	# The parser stops at a nesting depth of 128 with a ResourceLimit diagnostic.
	Bench.workload({ name: "roc nested parentheses", sizes: [8, 16, 32, 64, 120], setup: roc_parentheses, run: |text| RocSyntax.parse_str(text, { mode: Expression }) }),
	Bench.workload({ name: "roc operator chain", sizes: [256, 512, 1024, 2048, 4096], setup: |n| "x0${pieces(n, "", |i| " + x${i.to_str()} * 2")}", run: |text| RocSyntax.parse_str(text, { mode: Expression }) }),
	Bench.workload({ name: "html deep nesting", sizes: [64, 128, 256, 512, 1000], setup: |n| "${Str.repeat("<div>", n)}x${Str.repeat("</div>", n)}", run: |text| Html.parse_fragment(text, {}) }),
	Bench.workload({ name: "html list items", sizes: [128, 256, 512, 1024, 2048], setup: html_items, run: |text| Html.parse_fragment(text, {}) }),
	# The sample documents
	Bench.scenario({ name: "json sample (CycloneDX SBOM)", setup: || sample_json, run: |text| JsonValue.parse_str(text, {}) }),
	Bench.scenario({ name: "csv sample (orders export)", setup: || sample_csv, run: |text| CSV.parse_string_records(text, {}) }),
	Bench.scenario({ name: "yaml sample (GitHub Actions)", setup: || sample_yaml, run: |text| Yaml.parse_str(text, {}) }),
	Bench.scenario({ name: "xml sample (SVG logo)", setup: || sample_svg, run: |text| Xml.parse_str(text, {}) }),
	Bench.scenario({ name: "markdown sample (README)", setup: || sample_markdown, run: |text| Markdown.parse_str(text, {}) }),
	Bench.scenario({ name: "ofx sample (bank statement)", setup: || sample_ofx, run: |text| OFX.parse_str(text, {}) }),
	Bench.scenario({ name: "qif sample (bank statement)", setup: || sample_qif, run: |text| QIF.parse_str(text, {}) }),
])

## `[0, 1, …, n - 1]`.
indices : U64 -> List(U64)
indices = |n| {
	var $out = List.with_capacity(n)
	var $i = 0
	while $i < n {
		$out = $out.append($i)
		$i = $i + 1
	}
	$out
}

## `n` pieces, one per index, joined by `separator`.
pieces : U64, Str, (U64 -> Str) -> Str
pieces = |n, separator, piece| Str.join_with(indices(n).map(piece), separator)

json_array : U64 -> Str
json_array = |n| "[${
	pieces(
		n,
		",",
		|i| match i % 3 {
			0 => i.to_str()
			1 => "-${i.to_str()}.${(i % 97).to_str()}"
			_ => "${i.to_str()}e-${(i % 9).to_str()}"
		},
	)
}]"

json_keys : U64 -> Str
json_keys = |n| "{${pieces(n, ",", |i| "\"key${i.to_str()}\":${i.to_str()}")}}"

json_nested : U64 -> Str
json_nested = |n| "${Str.repeat("[", n)}0${Str.repeat("]", n)}"

json_escapes : U64 -> Str
json_escapes = |n| "\"${Str.repeat("\\n\\u00e9\\\"", n)}\""

csv_rows : U64 -> Str
csv_rows = |n| pieces(n, "\r\n", |i| "${i.to_str()},\"name ${i.to_str()}\",\"a, \"\"quoted\"\" note\",${(i * 37 % 1000).to_str()}.25")

csv_wide : U64 -> Str
csv_wide = |n| "${pieces(n, ",", |i| "f${i.to_str()}")}\n"

csv_quotes : U64 -> Str
csv_quotes = |n| "\"${Str.repeat("\"\"", n)}\"\n"

xml_flat : U64 -> Str
xml_flat = |n| "<root>${pieces(n, "", |i| "<item id=\"${i.to_str()}\">value ${i.to_str()}</item>")}</root>"

xml_nested : U64 -> Str
xml_nested = |n| "${Str.repeat("<a>", n)}x${Str.repeat("</a>", n)}"

xml_attributes : U64 -> Str
xml_attributes = |n| "<a ${pieces(n, " ", |i| "k${i.to_str()}=\"${i.to_str()}\"")}/>"

xml_entities : U64 -> Str
xml_entities = |n| "<a>${Str.repeat("&amp;&lt;&#65;&#x42;", n)}</a>"

xml_namespaced : U64 -> Str
xml_namespaced = |n| "<r:root xmlns:r=\"urn:r\" xmlns:x=\"urn:x\">${pieces(n, "", |i| "<x:item x:id=\"${i.to_str()}\" xmlns:y=\"urn:y${(i % 8).to_str()}\"><y:v>${i.to_str()}</y:v></x:item>")}</r:root>"

yaml_mapping : U64 -> Str
yaml_mapping = |n| pieces(n, "", |i| "key${i.to_str()}: value ${i.to_str()}\n")

yaml_nested : U64 -> Str
yaml_nested = |n| "${pieces(n - 1, "", |i| "${Str.repeat("  ", i)}k${i.to_str()}:\n")}${Str.repeat("  ", n - 1)}leaf: v\n"

yaml_sequences : U64 -> Str
yaml_sequences = |n| "${Str.repeat("- ", n)}x\n"

yaml_flow : U64 -> Str
yaml_flow = |n| "[${pieces(n, ", ", |i| i.to_str())}]\n"

yaml_scalars : U64 -> Str
yaml_scalars = |n| pieces(n, "", |i| "key${i.to_str()}: |-\n  abcdefgh\n")

markdown_paragraphs : U64 -> Str
markdown_paragraphs = |n| pieces(n, "\n", |i| "## Section ${i.to_str()}\n\nSome *emphasis*, `code` and a [link](https://example.com/${i.to_str()}).\n\n- item one\n- item **two**\n")

markdown_lists : U64 -> Str
markdown_lists = |n| pieces(n, "", |i| "${Str.repeat("  ", i)}- item ${i.to_str()}\n")

markdown_references : U64 -> Str
markdown_references = |n| "${pieces(n, " ", |i| "[link ${i.to_str()}][r${i.to_str()}]")}\n\n${pieces(n, "", |i| "[r${i.to_str()}]: https://example.com/${i.to_str()} \"Title ${i.to_str()}\"\n")}"

http_headers : U64 -> List(U8)
http_headers = |n| "GET / HTTP/1.1\r\nHost: example.com\r\n${pieces(n, "", |i| "X-Header-${i.to_str()}: value-${i.to_str()}\r\n")}\r\n".to_utf8()

http_chunks : U64 -> List(U8)
http_chunks = |n| "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n${Str.repeat("1\r\na\r\n", n)}0\r\n\r\n".to_utf8()

qif_transactions : U64 -> Str
qif_transactions = |n| "!Type:Bank\n${pieces(n, "", |i| "D27/08/2026\nT-${(i % 500).to_str()}.25\nPPayee ${i.to_str()}\nMMemo for ${i.to_str()}\n^\n")}"

ofx_transactions : U64 -> Str
ofx_transactions = |n| {
	head = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<?OFX OFXHEADER=\"200\" VERSION=\"220\" SECURITY=\"NONE\" OLDFILEUID=\"NONE\" NEWFILEUID=\"NONE\"?>\n<OFX><BANKMSGSRSV1><STMTTRNRS><TRNUID>1</TRNUID><STATUS><CODE>0</CODE><SEVERITY>INFO</SEVERITY></STATUS><STMTRS><CURDEF>USD</CURDEF><BANKACCTFROM><BANKID>121000248</BANKID><ACCTID>12345</ACCTID><ACCTTYPE>CHECKING</ACCTTYPE></BANKACCTFROM><BANKTRANLIST><DTSTART>20260101</DTSTART><DTEND>20260131</DTEND>"
	rows = pieces(n, "", |i| "<STMTTRN><TRNTYPE>DEBIT</TRNTYPE><DTPOSTED>20260115</DTPOSTED><TRNAMT>-${(i % 500).to_str()}.25</TRNAMT><FITID>${i.to_str()}</FITID><NAME>Payee ${i.to_str()}</NAME><MEMO>Memo ${i.to_str()}</MEMO></STMTTRN>")
	tail = "</BANKTRANLIST><LEDGERBAL><BALAMT>100.00</BALAMT><DTASOF>20260131</DTASOF></LEDGERBAL></STMTRS></STMTTRNRS></BANKMSGSRSV1></OFX>\n"
	"${head}${rows}${tail}"
}

roc_definitions : U64 -> Str
roc_definitions = |n| "module [f0]\n\n${pieces(n, "\n", |i| "## Doc ${i.to_str()}\nf${i.to_str()} : U64, Str -> { a : U64, b : List(Str) }\nf${i.to_str()} = |x, s| {\n\ty = x * ${i.to_str()} + 1\n\t{ a: y, b: [s, \"lit ${i.to_str()}\"] }\n}\n")}"

roc_parentheses : U64 -> Str
roc_parentheses = |n| "${Str.repeat("(", n)}1${Str.repeat(")", n)}"

asciidoc_sections : U64 -> Str
asciidoc_sections = |n| "= Title\n\n${pieces(n, "\n", |i| "== Section ${i.to_str()}\n\nA paragraph with *bold* and _emphasis_ ${i.to_str()}.\n\n* one\n* two\n")}"

html_items : U64 -> Str
html_items = |n| "<ul>${pieces(n, "", |i| "<li class=\"item\"><a href=\"/p/${i.to_str()}\">Item <b>${i.to_str()}</b></a></li>")}</ul>"

# Every generated shape is a document its parser accepts, so the workloads
# measure parsing and not the first error.
expect JsonValue.parse_str(json_array(64), {}).is_ok()
expect JsonValue.parse_str(json_keys(64), {}).is_ok()
expect JsonValue.parse_str(json_nested(2048), { max_depth: 4096 }).is_ok()
expect JsonValue.parse_str(json_escapes(64), {}).is_ok()
expect CSV.parse_string_records(csv_rows(16), {}).map_ok(|rows| rows.len()) == Ok(16)
expect CSV.parse_string_records(csv_wide(64), {}).is_ok()
expect CSV.parse_string_records(csv_quotes(64), {}).is_ok()
expect Xml.parse_str(xml_flat(16), {}).is_ok()
expect Xml.parse_str(xml_nested(2048), {}).is_ok()
expect Xml.parse_str(xml_attributes(2048), {}).is_ok()
expect Xml.parse_str(xml_entities(16), {}).is_ok()
expect Xml.Namespaced.parse_str(xml_namespaced(16), {}).is_ok()
expect Yaml.parse_str(yaml_mapping(16), {}).is_ok()
expect Yaml.parse_str(yaml_nested(96), {}).is_ok()
expect Yaml.parse_str(yaml_sequences(96), {}).is_ok()
expect RocSyntax.parse_str(roc_parentheses(120), { mode: Expression }).status == Complete
expect RocSyntax.parse_str("x0${pieces(64, "", |i| " + x${i.to_str()} * 2")}", { mode: Expression }).status == Complete
expect Markdown.parse_str(markdown_lists(256), {}).len() == 1
expect Html.parse_fragment("${Str.repeat("<div>", 1000)}x${Str.repeat("</div>", 1000)}", {}).is_ok()
expect Yaml.parse_str(yaml_flow(64), {}).is_ok()
expect Yaml.parse_str(yaml_scalars(16), {}).is_ok()
expect HTTP.Request.parse_bytes(http_headers(1024), {}).is_ok()
expect HTTP.Response.parse_bytes(http_chunks(64), {}).is_ok()
expect QIF.parse_str(qif_transactions(16), {}).is_ok()
expect OFX.parse_str(ofx_transactions(16), {}).is_ok()
expect RocSyntax.parse_str(roc_definitions(16), {}).status == Complete
expect AsciiDoc.parse_str(asciidoc_sections(16), {}).is_ok()
expect Html.parse_fragment(html_items(16), {}).is_ok()
