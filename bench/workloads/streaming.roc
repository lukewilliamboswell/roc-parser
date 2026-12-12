app [target] {
	parser: "../../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
}

import star.Bench
import star.Star
import star.Target
import parser.CSV
import parser.HTTP
import parser.JsonValue
import parser.OFX
import parser.QIF
import parser.Xml
import "../corpus/samples/bank-statement.ofx" as sample_ofx : Str

# Each byte arrives separately, so a decoder that reparses unfinished tokens
# on each new chunk will pay for the same prefix over and over.
target = Star.suite([
	fragmented("csv quoted field", |n| "\"${Str.repeat("é\"\"", n)}\"\r\n", |chunks| CSV.decoder({}).collect(chunks)),
	fragmented("json ndjson string", |n| "\"${Str.repeat("\\n", n)}\"\n", |chunks| JsonValue.record_decoder({ framing: Ndjson }).collect(chunks)),
	fragmented("json array string", |n| "[\"${Str.repeat("é", n)}\"]", |chunks| JsonValue.record_decoder({ framing: Array }).collect(chunks)),
	fragmented("json array items", |n| "[${Str.repeat("0,", n)}1]", |chunks| JsonValue.record_decoder({ framing: Array }).collect(chunks)),
	fragmented("xml entities", |n| "<x>${Str.repeat("&amp;", n)}</x>", |chunks| Xml.decoder({}).collect(chunks)),
	fragmented("xml namespaced attribute", |n| "<x xmlns:p='urn:p' p:a='${Str.repeat("a", n)}'/>", |chunks| Xml.Namespaced.decoder({}).collect(chunks)),
	fragmented("http request header", |n| "GET / HTTP/1.1\r\nHost: example.com\r\nX: ${Str.repeat("a", n)}\r\n\r\n", |chunks| HTTP.Request.decoder({}).collect(chunks)),
	fragmented("http response body", |n| "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n${Str.repeat("1\r\na\r\n", n)}0\r\n\r\n", |chunks| HTTP.Response.decoder({ methods: [Get].iter(), reader: {} }).collect(chunks)),
	fragmented("qif memo", |n| "!Type:Bank\nD27/08/2026\nT1\nM${Str.repeat("a", n)}\n^\n", |chunks| QIF.transaction_decoder({}).collect(chunks)),
	fragmented("qif fields", |n| "!Type:Bank\nD27/08/2026\nT1\n${Str.repeat("ANote\n", n)}^\n", |chunks| QIF.decoder({}).collect(chunks)),
	fragmented("ofx comment", |n| sample_ofx.replace_each("<OFX>", "<OFX><!--${Str.repeat("ab", n)}-->"), |chunks| OFX.decoder({}).collect(chunks)),
	fragmented("ofx memo", ofx_memo, |chunks| OFX.decoder({}).collect(chunks)),
])

fragmented : Str, (U64 -> Str), (Iter(List(U8)) -> Try(List(value), error)) -> Target
fragmented = |name, document, decode| Bench.workload({
	name,
	cases: [256, 512, 1024, 2048, 4096],
	max_growth: Linear,
	measure: Bench.input(|chunks| chunks.len()),
	setup: |n| document(n).to_utf8().map(|byte| [byte]),
	run: |chunks| decode(chunks.iter()) ?? crash "${name} failed to decode",
})

ofx_memo : U64 -> Str
ofx_memo = |n| sample_ofx.replace_each("record 0", Str.repeat("ab", n))

# Catch changes to the sample that would leave this workload at a fixed size.
expect ofx_memo(1024).count_utf8_bytes() == ofx_memo(512).count_utf8_bytes() + 1024
