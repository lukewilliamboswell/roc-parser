app [target] {
	parser: "../../package/main.roc",
	star: platform "../../../roc-fuzz/platform/main.roc",
}

import star.Bench
import star.Star
import parser.Parser

## roc-star workloads for the generic combinators. Each one grows the quantity
## its cost depends on: tokens, alternatives, nesting depth, or the input a
## failing branch reads before it backtracks. The inputs are built in `setup`,
## which is not measured. See docs/benchmarks.adoc.
target = Star.suite([
	Bench.workload({
		name: "many single bytes",
		sizes: [4096, 8192, 16384, 32768, 65536],
		setup: |n| Str.repeat("a", n),
		run: |text| Parser.Utf8.codeunit('a').many().parse_str(text),
	}),
	Bench.workload({
		name: "sep_by numbers",
		sizes: [1024, 2048, 4096, 8192, 16384],
		setup: |n| numbers(n),
		run: |text| Parser.Utf8.digits({}).sep_by(Parser.Utf8.codeunit(',')).parse_str(text),
	}),
	Bench.workload({
		name: "one_of alternatives",
		sizes: [16, 32, 64, 128, 256],
		setup: |n| { grammar: keywords(n), text: Str.join_with(List.repeat(keyword(n - 1), 64), " ") },
		run: |input| input.grammar.sep_by(Parser.Utf8.codeunit(' ')).parse_str(input.text),
	}),
	Bench.workload({
		name: "nested brackets",
		sizes: [64, 128, 256, 512, 1024],
		setup: |n| "${Str.repeat("[", n)}${Str.repeat("]", n)}",
		run: |text| tree({}).parse_str(text),
	}),
	Bench.workload({
		name: "backtrack after a long prefix",
		sizes: [4096, 8192, 16384, 32768, 65536],
		setup: |n| "${Str.repeat("a", n)}c",
		run: |text| Parser.alt(run_then('b'), run_then('c')).parse_str(text),
	}),
	Bench.workload({
		name: "failing parse at the end",
		sizes: [256, 512, 1024, 2048, 4096],
		setup: |n| "${Str.repeat("abc\n", n)}!",
		run: |text| Parser.one_of([Parser.Utf8.string("abc"), Parser.Utf8.string("\n")]).many().parse_str(text),
	}),
	Bench.workload({
		name: "chomp_until a distant byte",
		sizes: [4096, 8192, 16384, 32768, 65536],
		setup: |n| "${Str.repeat("x", n)}:1",
		run: |text| Parser.const(|n| n).skip(Parser.chomp_until(':')).skip(Parser.Utf8.codeunit(':')).keep(Parser.Utf8.digits({})).parse_str(text),
	}),
	Bench.workload({
		name: "span of identifiers",
		sizes: [1024, 2048, 4096, 8192, 16384],
		setup: |n| Str.join_with(List.repeat("name_0", n), " "),
		run: |text| Parser.span(Parser.chomp_while(is_word)).sep_by(Parser.Utf8.codeunit(' ')).parse_str(text),
	}),
])

numbers : U64 -> Str
numbers = |n| Str.join_with(indices(n).map(|i| (i * 7919 % 100000).to_str()), ",")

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

keyword : U64 -> Str
keyword = |i| "<${i.to_str()}>"

keywords : U64 -> Parser(List(U8), Str, _)
keywords = |n| Parser.one_of(indices(n).map(|i| Parser.Utf8.string(keyword(i))))

run_then : U8 -> Parser(List(U8), List(U8), _)
run_then = |last| Parser.chomp_while(|b| b == 'a').skip(Parser.Utf8.codeunit(last))

is_word : U8 -> Bool
is_word = |b| (b >= 'a' and b <= 'z') or (b >= '0' and b <= '9') or b == '_'

## `[` children `]`, recursively; the value is the number of brackets pairs.
tree : {} -> Parser(List(U8), U64, _)
tree = |{}| {
	Parser.const(|children| children.fold(1, |sum, child| sum + child))
		.skip(Parser.Utf8.codeunit('['))
		.keep(Parser.lazy(|_| tree({})).many())
		.skip(Parser.Utf8.codeunit(']'))
}
