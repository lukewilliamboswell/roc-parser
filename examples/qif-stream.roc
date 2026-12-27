app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.29.0/9WyaGWRAjfxQYBS6Q1BkXR3F1mauDvLUzQDaQmLVAWWC.tar.zst",
	parser: "../package/main.roc",
}
import cli.Stdin
import cli.Stdout
import parser.QIF
import parser.Parser

## Canonicalize QIF from stdin to stdout without retaining the document.
## Full success requires consuming the parser's Finished event.

main! = |_args| {
	for! chunk in (QIF.encoder({})).write_stream((QIF.decoder({})).values_stream(Stdin.chunks())) {
		Stdout.write_bytes!(chunk?)?
	}
	Ok({})
}
