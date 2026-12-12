app [target] {
	parser: "../../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
}

import star.Fuzz
import star.Star
import parser.RocSyntax

## One-shot allocation diagnostic. Same format-prefixed replay protocol as
## alloc.roc; the minimal driver avoids compiling unrelated formats.
test! : List(U8) => Fuzz.Outcome
test! = |bytes| {
	{ after, .. } = bytes.split_first('\n') ?? { before: [], after: [] }
	input = Str.from_utf8(after) ?? ""
	_measured = Star.measure!("parse", || RocSyntax.parse_str(input, {}))
	Fuzz.keep
}

target = Fuzz.target_with!({ name: "roc-syntax-alloc", examples: [], generator: Fuzz.raw_bytes, test!, show: Str.inspect })
