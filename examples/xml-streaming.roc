app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.29.0/9WyaGWRAjfxQYBS6Q1BkXR3F1mauDvLUzQDaQmLVAWWC.tar.zst",
	parser: "../package/main.roc",
}

import parser.Xml
import cli.Stdin
import cli.Stdout
import parser.Parser

## Count Atom entries from stdin without collecting the input or a tree.
## Names are matched by namespace, regardless of the source's chosen prefix.
main! = |_args| {
	# tag::count[]
	var $entries = 0.U64
	for! result in (Xml.Namespaced.decoder({ max_depth: 128 })).read_stream(Stdin.chunks()) {
		match result? {
			Value(Start({ name: { namespace: Uri("http://www.w3.org/2005/Atom"), local: "entry", .. }, .. })) => {
				$entries = $entries + 1
			}
			Finished(_) => Stdout.line!("${$entries.to_str()} entries")?
			_ => {}
		}
	}
	# end::count[]
	Ok({})
}
