## Parse records and documents in pure Roc. For custom grammars, [Parser]
## combines UTF-8 primitives and other parsers into reusable values.
##
## - Decode typed rows with [CSV] or configuration records with [Yaml].
## - Read and write financial records with [QIF] and [OFX].
## - Keep JSON member order and number spelling with [JsonValue].
## - Choose raw names or namespace resolution with [Xml].
## - Parse requests, responses and message pipelines with [HTTP].
## - Inspect document blocks with [Markdown] and [AsciiDoc].
## - Tokenize Roc source or walk its syntax tree with [RocSyntax].
## - Check documents, fragments and templates with [Html], [Svg] and [MathML].
##   [Markup] shares names, trees, placement rules and binding plans.
##
## For chunked input, construct a decoder for the format and call
## `decoder.read_iter(chunks)` or `decoder.read_stream(source)`.
## See the examples at https://lukewilliamboswell.github.io/roc-parser/
package
	[
		AsciiDoc,
		CSV,
		HTTP,
		Html,
		JsonValue,
		Markdown,
		Markup,
		MathML,
		OFX,
		Parser,
		QIF,
		RocSyntax,
		Svg,
		Xml,
		Yaml,
	]
	{
		unicode: "https://github.com/roc-lang/unicode/releases/download/4.4.1/7aDTnWAtMcnE4fwtFAbRDehuW4NTSBXZmQD73WdEMG4C.tar.zst",
	}
