app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
}
import star.Fuzz
import star.Star
import parser.Yaml

## Diagnostic only: `measure` reports the allocations of one UTF-8 YAML input.
## Never include this target in fuzz campaigns.
test! : List(U8) => Fuzz.Outcome
test! = |bytes| {
	input = Str.from_utf8(bytes) ?? ""
	_measured = Star.measure!("parse", || Yaml.parse_str(input, {}))
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [],
	name: "yaml-alloc-diagnostic",
	generator: Fuzz.raw_bytes,
	test!,
	show: |bytes| Str.inspect(Str.from_utf8(bytes)),
})
