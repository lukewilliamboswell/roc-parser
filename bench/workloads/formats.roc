app [target] {
	parser: "../../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
}

import star.Bench
import star.Star
import star.Target
import parser.AsciiDoc
import parser.CSV
import parser.HTTP
import parser.Html
import parser.JsonValue
import parser.MathML
import parser.Markdown
import parser.OFX
import parser.QIF
import parser.RocSyntax
import parser.Svg
import parser.Xml
import parser.Yaml
import "../corpus/samples/sbom-cyclonedx.json" as sample_json : Str
import "../corpus/samples/orders-export.csv" as sample_csv : Str
import "../corpus/samples/github-actions.yaml" as sample_yaml : Str
import "../corpus/samples/logo.svg" as sample_svg : Str
import "../corpus/samples/project-readme.md" as sample_markdown : Str
import "../corpus/samples/bank-statement.ofx" as sample_ofx : Str
import "../corpus/samples/bank-statement.qif" as sample_qif : Str

# Fit parsing costs against UTF-8 bytes. Indented cases can grow quadratically
# in depth even when the parser only reads each byte once.
document : Str, List(U64), (U64 -> Str), (Str -> output) -> Target
document = |name, cases, setup, run| Bench.workload({
	name,
	cases,
	setup,
	run,
	max_growth: Linear,
	measure: Bench.input(Str.count_utf8_bytes),
})

# A rejection would only measure the prefix up to the first error.
accepted : Try(value, error) -> value
accepted = |result| result ?? crash "benchmark document rejected"

complete : RocSyntax.Parsed -> RocSyntax.Parsed
complete = |parsed| if (parsed.status == Complete) parsed else crash "incomplete Roc parse"

target = Star.suite([
	# JSON
	document("json long array", [2048, 4096, 8192, 16384, 32768], json_array, |text| accepted(JsonValue.parse_str(text, {}))),
	document("json many keys", [1024, 2048, 4096, 8192, 16384], json_keys, |text| accepted(JsonValue.parse_str(text, {}))),
	Bench.workload({
		name: "json sorted keys",
		cases: [1024, 2048, 4096, 8192, 16384],
		setup: |n| {
			text = json_keys(n)
			{ value: accepted(JsonValue.parse_str(text, {})), bytes: text.count_utf8_bytes() }
		},
		run: |input| accepted(input.value.encode({ sort_keys: True })),
		measure: Bench.input(|input| input.bytes),
		max_growth: Linear,
	}),
	document("json deep nesting", [128, 256, 512, 1024, 2048], json_nested, |text| accepted(JsonValue.parse_str(text, { max_depth: 4096 }))),
	document("json escaped string", [2048, 4096, 8192, 16384, 32768], json_escapes, |text| accepted(JsonValue.parse_str(text, {}))),
	# CSV
	document("csv rows", [512, 1024, 2048, 4096, 8192], csv_rows, |text| accepted(CSV.parse_string_records(text, {}))),
	document("csv wide row", [1024, 2048, 4096, 8192, 16384], csv_wide, |text| accepted(CSV.parse_string_records(text, {}))),
	document("csv escaped quotes", [4096, 8192, 16384, 32768, 65536], csv_quotes, |text| accepted(CSV.parse_string_records(text, {}))),
	# XML
	document("xml flat children", [512, 1024, 2048, 4096, 8192], xml_flat, |text| accepted(Xml.parse_str(text, {}))),
	document("xml deep nesting", [256, 512, 1024, 2048, 4096], xml_nested, |text| accepted(Xml.parse_str(text, {}))),
	document("xml many attributes", [256, 512, 1024, 2048, 4096], xml_attributes, |text| accepted(Xml.parse_str(text, {}))),
	Bench.workload({
		name: "xml sorted attributes",
		cases: [256, 512, 1024, 2048, 4096],
		setup: |n| {
			text = xml_attributes(n)
			{ value: accepted(Xml.Namespaced.parse_str(text, {})), bytes: text.count_utf8_bytes() }
		},
		run: |input| accepted(input.value.encode({ attribute_order: SortedBy(|name| name.local) })),
		measure: Bench.input(|input| input.bytes),
		max_growth: Linear,
	}),
	document("xml entities", [1024, 2048, 4096, 8192, 16384], xml_entities, |text| accepted(Xml.parse_str(text, {}))),
	document("xml namespaced children", [256, 512, 1024, 2048, 4096], xml_namespaced, |text| accepted(Xml.Namespaced.parse_str(text, {}))),
	# YAML
	document("yaml block mapping", [256, 512, 1024, 2048, 4096], yaml_mapping, |text| accepted(Yaml.parse_str(text, {}))),
	# YAML nesting stops at depth 100.
	document("yaml nested mapping", [12, 24, 48, 96], yaml_nested, |text| accepted(Yaml.parse_str(text, {}))),
	document("yaml nested sequences", [12, 24, 48, 96], yaml_sequences, |text| accepted(Yaml.parse_str(text, {}))),
	document("yaml flow sequence", [1024, 2048, 4096, 8192, 16384], yaml_flow, |text| accepted(Yaml.parse_str(text, {}))),
	document("yaml block scalars", [256, 512, 1024, 2048, 4096], yaml_scalars, |text| accepted(Yaml.parse_str(text, {}))),
	# Markdown
	document("markdown paragraphs", [128, 256, 512, 1024, 2048], markdown_paragraphs, |text| Markdown.parse_str(text, {})),
	document("markdown unclosed emphasis", [1024, 2048, 4096, 8192, 16384], |n| "${Str.repeat("*a ", n)}\n", |text| Markdown.parse_str(text, {})),
	document("markdown nested brackets", [512, 1024, 2048, 4096, 8192], |n| "${Str.repeat("[", n)}a${Str.repeat("]", n)}\n", |text| Markdown.parse_str(text, {})),
	document("markdown deep blockquote", [64, 128, 256, 512, 1024], |n| "${Str.repeat(">", n)} a\n", |text| Markdown.parse_str(text, {})),
	document("markdown nested lists", [16, 32, 64, 128, 256], markdown_lists, |text| Markdown.parse_str(text, {})),
	document("markdown reference links", [128, 256, 512, 1024, 2048], markdown_references, |text| Markdown.parse_str(text, {})),
	document("markdown definitions in one paragraph", [128, 256, 512, 1024, 2048], |n| pieces(n, "", |i| "[r${i.to_str()}]: /u${i.to_str()}\n"), |text| Markdown.parse_str(text, {})),
	document("markdown backtick runs", [512, 1024, 2048, 4096, 8192], |n| "${Str.repeat("`a``", n)}\n", |text| Markdown.parse_str(text, {})),
	# HTTP
	Bench.workload({ name: "http many headers", max_growth: Linear, measure: Bench.input(|input| input.len()), cases: [64, 128, 256, 512, 1024], setup: http_headers, run: |bytes| accepted(HTTP.Request.parse_bytes(bytes, {})) }),
	Bench.workload({ name: "http tiny chunks", max_growth: Linear, measure: Bench.input(|input| input.len()), cases: [1024, 2048, 4096, 8192, 16384], setup: http_chunks, run: |bytes| accepted(HTTP.Response.parse_bytes(bytes, {})) }),
	# Banking
	document("qif long memo", [8192, 16384, 32768, 65536, 131072], |n| "!Type:Bank\nD27/08/2026\nT1\nM${Str.repeat("a", n)}\n^\n", |text| accepted(QIF.parse_str(text, {}))),
	document("qif transactions", [256, 512, 1024, 2048, 4096], qif_transactions, |text| accepted(QIF.parse_str(text, {}))),
	document("ofx transactions", [128, 256, 512, 1024, 2048], ofx_transactions, |text| accepted(OFX.parse_str(text, {}))),
	# Roc, AsciiDoc and HTML
	document("roc definitions", [128, 256, 512, 1024, 2048], roc_definitions, |text| complete(RocSyntax.parse_str(text, {}))),
	document("asciidoc sections", [64, 128, 256, 512, 1024], asciidoc_sections, |text| accepted(AsciiDoc.parse_str(text, {}))),
	# The parser stops at a nesting depth of 128 with a ResourceLimit diagnostic.
	document("roc nested parentheses", [8, 16, 32, 64, 120], roc_parentheses, |text| complete(RocSyntax.parse_str(text, { mode: Expression }))),
	document("roc operator chain", [256, 512, 1024, 2048, 4096], |n| "x0${pieces(n, "", |i| " + x${i.to_str()} * 2")}", |text| complete(RocSyntax.parse_str(text, { mode: Expression }))),
	document("html deep nesting", [64, 128, 256, 512, 1000], |n| "${Str.repeat("<div>", n)}x${Str.repeat("</div>", n)}", |text| accepted(Html.parse_fragment(text, {}))),
	document("html list items", [128, 256, 512, 1024, 2048], html_items, |text| accepted(Html.parse_fragment(text, {}))),
	document("svg path commands", [1024, 2048, 4096, 8192, 16384], svg_path, |text| accepted(Svg.parse_str(text, {}))),
	document("svg nested groups", [32, 64, 128, 256, 512], svg_groups, |text| accepted(Svg.parse_fragment(text, {}))),
	document("mathml fractions", [64, 128, 256, 512, 1024], mathml_fractions, |text| accepted(MathML.parse_str(text, {}))),
	document("mathml nested roots", [32, 64, 128, 256, 512], mathml_roots, |text| accepted(MathML.parse_fragment(text, {}))),
	# Multiple diagnostics in reverse tree order must not rescan the source.
	document("html warnings", [32, 64, 128, 256, 512], |n| Str.repeat("<unknown thing='x'></unknown>\r\n", n), |text| accepted(Html.parse_fragment(text, { allow_unknown_elements: True, allow_unknown_attributes: True }))),
	document("html repairs", [32, 64, 128, 256, 512], |n| Str.repeat("<br>\u(0)\n", n), |text| accepted(Html.parse_fragment(text, { recovery: Browser }))),
	document("svg warnings", [32, 64, 128, 256, 512], |n| Str.repeat("<path custom='a'/>\r\n", n), |text| accepted(Svg.parse_fragment(text, { allow_unknown_attributes: True }))),
	document("mathml warnings", [32, 64, 128, 256, 512], |n| Str.repeat("<mi custom='b'>x</mi>\n", n), |text| accepted(MathML.parse_fragment(text, { allow_unknown_attributes: True }))),
	Bench.workload({
		name: "asciidoc duplicate section ids",
		cases: [64, 128, 256, 512, 1024],
		max_growth: Linear,
		setup: |n| accepted(AsciiDoc.parse_str(Str.repeat("== Same\n\n", n), {})),
		run: AsciiDoc.render_html,
	}),
	Bench.workload({
		name: "asciidoc updated attributes",
		cases: [256, 512, 1024, 2048, 4096],
		max_growth: Linear,
		setup: asciidoc_attributes,
		run: updated_attributes,
	}),
	# The sample documents
	Bench.scenario({ name: "json sample (CycloneDX SBOM)", setup: || sample_json, run: |text| JsonValue.parse_str(text, {}) }),
	Bench.scenario({ name: "csv sample (orders export)", setup: || sample_csv, run: |text| CSV.parse_string_records(text, {}) }),
	Bench.scenario({ name: "yaml sample (GitHub Actions)", setup: || sample_yaml, run: |text| Yaml.parse_str(text, {}) }),
	Bench.scenario({ name: "xml sample (SVG logo)", setup: || sample_svg, run: |text| Xml.parse_str(text, {}) }),
	Bench.scenario({ name: "markdown sample (README)", setup: || sample_markdown, run: |text| Markdown.parse_str(text, {}) }),
	Bench.scenario({ name: "ofx sample (bank statement)", setup: || sample_ofx, run: |text| OFX.parse_str(text, {}) }),
	Bench.scenario({ name: "qif sample (bank statement)", setup: || sample_qif, run: |text| QIF.parse_str(text, {}) }),
])

svg_path : U64 -> Str
svg_path = |n| "<svg xmlns='http://www.w3.org/2000/svg'><path d='M0 0${Str.repeat("L1 2", n)}z'/></svg>"

svg_groups : U64 -> Str
svg_groups = |n| "${Str.repeat("<g>", n)}<circle r='1'/>${Str.repeat("</g>", n)}"

mathml_fractions : U64 -> Str
mathml_fractions = |n| "<math xmlns='http://www.w3.org/1998/Math/MathML'>${Str.repeat("<mfrac><mi>x</mi><mn>2</mn></mfrac>", n)}</math>"

mathml_roots : U64 -> Str
mathml_roots = |n| "${Str.repeat("<msqrt>", n)}<mi>x</mi>${Str.repeat("</msqrt>", n)}"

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

asciidoc_attributes : U64 -> List(AsciiDoc.Attribute)
asciidoc_attributes = |n| indices(n).map(|i| { name: "key${i.to_str()}", value: "seed" })

# Change the seed before taking a snapshot, so serializing the block
# exercises insertion order after updates as well as bulk construction.
updated_attributes : List(AsciiDoc.Attribute) -> List(AsciiDoc.Attribute)
updated_attributes = |seed| {
	doc = accepted(AsciiDoc.parse_str(":added: new\n\nBody", { attributes: seed }))
	match doc.blocks.last() {
		Ok(Rich(node)) => AsciiDoc.materialize_attributes(node.attrs)
		_ => crash "expected a paragraph with attributes"
	}
}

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
expect {
	attributes = asciidoc_attributes(128)
	view = updated_attributes(attributes)
	view.keep_if(|item| item.name.starts_with("key")) == attributes and view.contains({ name: "added", value: "new" })
}
expect Html.parse_fragment(html_items(16), {}).is_ok()

expect Svg.parse_str(svg_path(16), {}).is_ok()
expect Svg.parse_fragment(svg_groups(32), {}).is_ok()
expect MathML.parse_str(mathml_fractions(16), {}).is_ok()
expect MathML.parse_fragment(mathml_roots(32), {}).is_ok()
expect JsonValue.parse_str(sample_json, {}).is_ok()
expect CSV.parse_string_records(sample_csv, {}).is_ok()
expect Yaml.parse_str(sample_yaml, {}).is_ok()
expect Xml.parse_str(sample_svg, {}).is_ok()
expect !Markdown.parse_str(sample_markdown, {}).is_empty()
expect OFX.parse_str(sample_ofx, {}).is_ok()
expect QIF.parse_str(sample_qif, {}).is_ok()

expect {
	html = Html.parse_fragment(Str.repeat("<unknown thing='x'></unknown>\r\n", 16), { allow_unknown_elements: True, allow_unknown_attributes: True })?
	repaired = Html.parse_fragment(Str.repeat("<br>\u(0)\n", 16), { recovery: Browser })?
	svg = Svg.parse_fragment(Str.repeat("<path custom='a'/>\r\n", 16), { allow_unknown_attributes: True })?
	mathml = MathML.parse_fragment(Str.repeat("<mi custom='b'>x</mi>\n", 16), { allow_unknown_attributes: True })?
	html.parsed.diagnostics.len() == 32 and repaired.parsed.diagnostics.len() == 16 and svg.parsed.diagnostics.len() == 16 and mathml.parsed.diagnostics.len() == 16
}
