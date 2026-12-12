# roc-parser

[![OpenSSF Best Practices](https://www.bestpractices.dev/projects/14421/badge)](https://www.bestpractices.dev/projects/14421)
[![Roc-Lang][roc_badge]][roc_link]

Read CSV into records, check markup during compilation, or build a parser
for your own format in [Roc](https://www.roc-lang.org/). The package runs on
any Roc platform. For example, after `import parser.CSV`, the return type
tells the decoder how to read each row.

```roc
Planet : { name : Str, moons : U64 }

planets : Str -> Try(List(Planet), [InvalidCsv(CSV.Error)])
planets = |text| CSV.decode_str(text, {})
```

`planets("name,moons\nMars,2")` returns `Ok([{ name: "Mars", moons: 2 }])`.
See the [complete example](docs/examples/getting-started-csv.roc) for error
handling and output.

## Try it

Install the Roc compiler named in the
[latest release](https://github.com/lukewilliamboswell/roc-parser/releases/latest).
Unzip that release's `roc-parser-examples-<version>.zip` and run
`roc csv-movies.roc` from its `examples/` directory. To use the package in
your own app, follow [Getting started](docs/getting-started.adoc).

## Choose a parser

| Format | Specification | Manual | Throughput |
| --- | --- | --- | ---: |
| CSV | RFC 4180, with common relaxations | [Reading CSV](docs/csv.adoc) | 51 MB/s<br>vs encoding/csv (Go) 420 MB/s |
| QIF | Quicken bank/cash/card records | [Reading QIF](docs/qif.adoc) | 23 MB/s<br>vs qif_parser (Rust)† 190 MB/s |
| OFX | Banking/card statements in SGML and XML | [Reading OFX](docs/ofx.adoc) | 4.4 MB/s<br>vs ofx-rs (Rust) 120 MB/s |
| YAML | A configuration subset of YAML 1.2 | [Reading YAML](docs/yaml.adoc) | 54 MB/s<br>vs yaml-rust2 (Rust) 59 MB/s |
| XML | XML 1.0 well-formedness, without DTDs | [Reading XML](docs/xml.adoc) | 150 MB/s<br>vs roxmltree (Rust)† 300 MB/s |
| HTML | HTML document and fragment parsing, with explicit recovery | [Reading markup](docs/markup.adoc) | 60 MB/s<br>vs x/net/html (Go)‡ 75 MB/s |
| SVG | SVG vocabulary and common value grammars in XML or HTML syntax | [Reading markup](docs/markup.adoc) | 46 MB/s<br>vs roxmltree (Rust)†‡ 450 MB/s |
| MathML | Core and common Presentation MathML | [Reading markup](docs/markup.adoc) | 22 MB/s<br>vs roxmltree (Rust)†‡ 210 MB/s |
| JSON | RFC 8259, with opt-in relaxations and checks; reads and writes | [Reading JSON](docs/json.adoc) | 94 MB/s<br>vs serde_json (Rust) 180 MB/s |
| Markdown | CommonMark 0.31.2 with GFM extensions | [Reading Markdown](docs/markdown.adoc) | 51 MB/s<br>vs pulldown-cmark (Rust) 200 MB/s |
| AsciiDoc | Block parsing, preprocessing and embedded HTML | [Reading AsciiDoc](docs/asciidoc.adoc) | 9 MB/s<br>vs Asciidoctor (Ruby) 2 MB/s |
| HTTP/1.1 | RFC 9112 and RFC 9110 message syntax | [Reading HTTP](docs/http.adoc) | 350 MB/s<br>vs httparse (Rust) 1700 MB/s |
| Roc source | Lossless tokens and indexed syntax trees | [Parsing Roc source](docs/roc-syntax.adoc) | 230 MB/s<br>vs Roc compiler parser (Zig) 270 MB/s |
| Your own | Parser combinators | [Your first parser](docs/combinator-primer.adoc) | Varies |

Each cell shows Roc versus the fastest measured reference parser. Measured
on an AMD Ryzen 7 9700X under Linux using one pinned logical core. Roc apps
were built with `nightly-2026-11-15-f25da45` and `--opt=speed --debug`. Figures are
medians of seven calibrated batches targeting 200 ms, including parsing,
result construction and checksum traversal, excluding I/O. Inputs are
representative ~64 KiB documents (HTTP: a 555-byte request head).
MB/s uses 1,000,000 bytes per MB.

Reference libraries construct different result models. † Uses caller-bound
borrowing; Roc supports shared slices with reference-counted ownership.
`qif_parser` also uses floating-point amounts. ‡ Builds a DOM; Roc also
retains source information and validates vocabulary and values. See the
[method and reproduction command](docs/benchmarks.adoc#_reproduce_the_readme_throughput_table).
Reproduced reports include library versions and full measurement receipts.

Read [chunks](docs/streaming.adoc) for CSV, QIF, OFX, JSON records, XML
and HTTP. For fixed input, [check literals and imported files at compile
time](docs/compile-time-parsing.adoc).

## Documentation

- [The roc-parser manual](https://lukewilliamboswell.github.io/roc-parser/)
  ([PDF](https://lukewilliamboswell.github.io/roc-parser/roc-parser.pdf))
- [API reference](https://lukewilliamboswell.github.io/roc-parser/api/)
- [Runnable examples](examples/) against the package source
- [Compiler compatibility and upgrades](docs/compatibility.adoc)

## Contributing and security

See [CONTRIBUTING.md](CONTRIBUTING.md) for the development, testing and
fuzzing workflow. Report security vulnerabilities privately as described in
[SECURITY.md](SECURITY.md).

## License

[UPL-1.0](LICENSE)

[roc_badge]: https://img.shields.io/endpoint?url=https%3A%2F%2Froc-lang.org%2Fbadge%2Froc.json
[roc_link]: https://github.com/roc-lang/roc
