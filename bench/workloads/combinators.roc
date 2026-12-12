app [target] {
	parser: "../../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
}

import star.Bench
import star.Star
import parser.Parser

# The case size counts tokens, alternatives, nesting depth or bytes scanned.
target = Star.suite([
	Bench.workload({
		name: "many single bytes",
		max_growth: Linear,
		cases: [4096, 8192, 16384, 32768, 65536],
		setup: |n| Str.repeat("a", n),
		run: |text| Parser.Utf8.codeunit('a').many().parse_str(text),
	}),
	Bench.workload({
		name: "sep_by numbers",
		max_growth: Linear,
		cases: [1024, 2048, 4096, 8192, 16384],
		setup: numbers,
		run: |text| Parser.Utf8.digits({}).sep_by(Parser.Utf8.codeunit(',')).parse_str(text),
	}),
	Bench.workload({
		name: "one_of alternatives",
		max_growth: Linear,
		cases: [16, 32, 64, 128, 256],
		setup: |n| { grammar: keywords(n), text: Str.join_with(List.repeat(keyword(n - 1), 64), " ") },
		run: |input| input.grammar.sep_by(Parser.Utf8.codeunit(' ')).parse_str(input.text),
	}),
	Bench.workload({
		name: "nested brackets",
		max_growth: Linear,
		cases: [64, 128, 256, 512, 1024],
		setup: |n| "${Str.repeat("[", n)}${Str.repeat("]", n)}",
		run: |text| tree({}).parse_str(text),
	}),
	Bench.workload({
		name: "backtrack after a long prefix",
		max_growth: Linear,
		cases: [4096, 8192, 16384, 32768, 65536],
		setup: |n| "${Str.repeat("a", n)}c",
		run: |text| Parser.alt(run_then('b'), run_then('c')).parse_str(text),
	}),
	Bench.workload({
		name: "failing parse at the end",
		max_growth: Linear,
		cases: [256, 512, 1024, 2048, 4096],
		setup: |n| "${Str.repeat("abc\n", n)}!",
		run: |text| Parser.one_of([Parser.Utf8.string("abc"), Parser.Utf8.string("\n")]).many().parse_str(text),
	}),
	Bench.workload({
		name: "chomp_until a distant byte",
		max_growth: Linear,
		cases: [4096, 8192, 16384, 32768, 65536],
		setup: |n| "${Str.repeat("x", n)}:1",
		run: |text| Parser.const(|n| n).skip(Parser.chomp_until(':')).skip(Parser.Utf8.codeunit(':')).keep(Parser.Utf8.digits({})).parse_str(text),
	}),
	Bench.workload({
		name: "span of identifiers",
		max_growth: Linear,
		cases: [1024, 2048, 4096, 8192, 16384],
		setup: |n| Str.join_with(List.repeat("name_0", n), " "),
		run: |text| Parser.span(Parser.chomp_while(is_word)).sep_by(Parser.Utf8.codeunit(' ')).parse_str(text),
	}),
])

numbers : U64 -> Str
numbers = |n| Str.join_with(indices(n).map(|i| (i * 7919 % 100000).to_str()), ",")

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

keyword : U64 -> Str
keyword = |i| "<${i.to_str()}>"

keywords : U64 -> Parser(List(U8), Str, _)
keywords = |n| Parser.one_of(indices(n).map(|i| Parser.Utf8.string(keyword(i))))

run_then : U8 -> Parser(List(U8), List(U8), _)
run_then = |last| Parser.chomp_while(|b| b == 'a').skip(Parser.Utf8.codeunit(last))

is_word : U8 -> Bool
is_word = |b| (b >= 'a' and b <= 'z') or (b >= '0' and b <= '9') or b == '_'

# Count bracket pairs in a recursive tree.
tree : {} -> Parser(List(U8), U64, _)
tree = |{}| {
	Parser.const(|children| children.fold(1, |sum, child| sum + child))
		.skip(Parser.Utf8.codeunit('['))
		.keep(Parser.lazy(|_| tree({})).many())
		.skip(Parser.Utf8.codeunit(']'))
}

expect keywords(256).parse_str(keyword(255)) == Ok(keyword(255))
expect tree({}).parse_str("[[[]][]]") == Ok(4)
expect Parser.alt(run_then('b'), run_then('c')).parse_str("aaac") == Ok("aaa".to_utf8())
expect Parser.Utf8.digits({}).sep_by(Parser.Utf8.codeunit(',')).parse_str(numbers(3)) == Ok([0, 7919, 15838])
expect match Parser.one_of([Parser.Utf8.string("abc"), Parser.Utf8.string("\n")]).many().parse_str("abc\n!") {
	Err(ParseError(error)) => error.location == Text({ offset: 4, line: 2, column: 1 })
	Ok(_) => False
}
