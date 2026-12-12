# roc-parser's development environments and the tasks CI and contributors run.
#
# Needs the roc-blueprint 0.15.0 `blueprint` binary, the release this file's
# platform URL names (docs/contributing.adoc says how to install it), and the
# latest Roc nightly on PATH as `roc`. From the repository root:
#
#     blueprint run check           # everything a pull request must pass
#     blueprint run check -- fuzz   # one section of it; `-- --list` names them
#     blueprint run fuzz-smoke      # build every fuzz target and replay its seeds
#     blueprint run docs            # the manual (HTML and PDF) and the API reference
#     blueprint run bench-quick     # a short comparison with Go, Rust and Python (Nix)
#     blueprint run bench           # the full comparison (Nix)
#     blueprint tasks               # every task
#
# The package compiler is never pinned here. Every task that builds or tests
# the package expects `roc` of the machine, which in CI is the nightly that
# roc-automation/actions/setup-roc-nightly installs. Roc orchestration uses the separate fixed
# `roc-stable` compiler; Python remains for independent parser harnesses.
#
# Zig 0.17.0 builds the compiler's own parser as the RocSyntax oracle. It is
# downloaded and checked against Blueprint.lock for the local oracle task.
# Nix supplies the local Ruby oracle and benchmark Go, Rust and Python toolchains
# from the nixpkgs revision Blueprint.lock records. Their
# libraries are pinned separately, by bench/compare/rust/Cargo.lock,
# bench/compare/go/go.sum and bench/compare/python/requirements.txt.
app [config] { pf: platform "https://github.com/lukewilliamboswell/roc-blueprint/releases/download/0.15.0/5giAmGTfXJEHeG1gewGLv1fCGsF8cWowLJLkk7qij9di.tar.zst" }

import pf.Config
import pf.System
import pf.Recipes

zig : System -> Config.Download
zig = |system| {
	base = "https://ziglang.org/download/0.17.0"
	match system {
		"x86_64-linux" => Archive("${base}/zig-x86_64-linux-0.17.0.tar.xz", TarXz, "zig-x86_64-linux-0.17.0/zig")
		"aarch64-darwin" => Archive("${base}/zig-aarch64-macos-0.17.0.tar.xz", TarXz, "zig-aarch64-macos-0.17.0/zig")
		_ => Unavailable
	}
}

config = [
	Name("roc-parser"),
	Systems(["x86_64-linux", "aarch64-darwin"]),
	Packages("nix", From(NixPackages("github:NixOS/nixpkgs/nixos-unstable"))),
	# The package and its release artifacts, built with the machine's nightly.
	Environment(
		"tooling",
		[
			Programs([Fetch("roc-stable", Recipes.roc_release("0.1.0"))]),
			RocPackages([
				"https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
				"https://github.com/roc-lang/http/releases/download/1.0.0/6ZUwqYhCS8PU9Mo6MF7oV82ET2o7KYb57CLKDq4cq4sS.tar.zst",
				"https://github.com/lukewilliamboswell/weaver/releases/download/0.10.2/7CdYzjBAJmprmnK45oTpmH6BXt76ZASN2Ck5uZQEoWsK.tar.zst",
				"https://github.com/lukewilliamboswell/roc-ansi/releases/download/0.13.3/BioPdu7WjVhTB2j1HaomKMi8htxsuwqwr79GbXY5nAUf.tar.zst",
				"https://github.com/roc-lang/path/releases/download/4.0.0/7YfABZPwJAXtLBY2vm8FqMyGAtNxncCJ65HdNKHFGNnE.tar.zst",
				"https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
				"https://github.com/lukewilliamboswell/rocsat/releases/download/0.0.2/3vAUWAXKSUvBxELd63BG4FjmGjgrJoHscu2GVFQTHhu.tar.zst",
				"https://github.com/roc-lang/unicode/releases/download/4.3.3/AJfFMmhvmbgn7THAF1E1sofC3dZaVWPFmVV7GH8Bc7k7.tar.zst",
			]),
		],
	),
	Environment("package", [Extend("tooling"), Programs([Fetch("blueprint-sbom", Recipes.file("https://github.com/lukewilliamboswell/roc-blueprint/releases/download/0.15.0/blueprint-sbom-{system}-0.15.0")), Fetch("roc-policy", Recipes.file("https://github.com/lukewilliamboswell/roc-automation/releases/download/tools-0.14.0/roc-policy-{system}")), Fetch("release-package", Recipes.file("https://github.com/lukewilliamboswell/roc-automation/releases/download/tools-0.14.0/release-package-{system}"))]), Expect(["blueprint", "roc", "python3", "openssl", "git", "rm", "mkdir", "cp", "tar", "unzip", "zip", "chmod", "touch", "env"])]),
	# The reference implementations the checks compare with. The Python
	# oracles and the Asciidoctor gem are pinned by scripts/ and installed
	# under .roc-parser-tmp/.
	Environment("oracles", [Extend("package"), Programs([Fetch("zig", zig)]), Expect(["ruby", "gem", "node", "npm", "java"])]),
	# Optional locked Ruby activation for local oracle comparisons.
	Environment("oracle-ruby", [Tools(["nix#ruby_3_4"])]),
	# Shared release utilities run without a local build compiler.
	Environment("release", [Extend("package"), Expect(["gh"])]),
	Environment("docs", [Extend("release"), Programs([Fetch("roc-docs", Recipes.file("https://github.com/lukewilliamboswell/roc-automation/releases/download/tools-0.14.0/roc-docs-{system}"))])]),
	Environment("bench", [Tools(["nix#go", "nix#cargo", "nix#rustc", "nix#python313", "nix#git"]), Expect(["roc"])]),
	Shell("default", [Use("oracles")]),
	Shell("oracle-ruby", [Use("oracle-ruby")]),
	Shell("bench", [Use("bench")]),
	# Everything a pull request must pass; `blueprint run check -- --list`.
	Task("policy", [Use("package"), Run(["roc-policy", "check", "--root", "."])]),
	Task("check", [Use("package"), Run(["scripts/check_all.roc"])]),
	# Native checks and explicit local comparison tasks.
	Task("test", [Use("package"), Run(["scripts/test_package.roc"])]),
	Task("scaling", [Use("package"), Run(["scripts/scaling.roc"])]),
	Task("fuzz-smoke", [Use("package"), Run(["scripts/fuzz.roc", "smoke"])]),
	Task("fuzz", [Use("package"), Run(["scripts/fuzz.roc"])]),
	Task("automation-tests", [Use("package"), Run(["scripts/test_automation.roc"])]),
	Task("literals", [Use("package"), Run(["scripts/check_literals.roc"])]),
	Task("generate", [Use("package"), Run(["scripts/generate.roc"])]),
	Task("doc-examples", [Use("package"), Run(["scripts/check_doc_examples.roc"])]),
	Task("conformance", [Use("package"), Run(["scripts/check_conformance.roc"])]),
	Task("asciidoc", [Use("oracles"), Run(["scripts/check_asciidoc.roc"])]),
	Task("markup", [Use("oracles"), Run(["python3", "scripts/review_markup.py", "check"])]),
	Task("markup-campaign", [Use("oracles"), Run(["python3", "scripts/review_markup.py", "campaign"])]),
	Task("roc-syntax", [Use("oracles"), Run(["python3", "scripts/check_roc_syntax.py"])]),
	Task("bench", [Use("bench"), Run(["python3", "scripts/bench.py", "--allocations", "--blueprint"])]),
	Task("bench-quick", [Use("bench"), Run(["python3", "scripts/bench.py", "--quick", "--blueprint"])]),
	Task("streaming-bench", [Use("bench"), Run(["python3", "scripts/bench.py", "--streaming", "--formats", "json,xml,http", "--blueprint"])]),
	# Shared packaging and documentation; the release workflow owns publishing.
	Task("sbom-composition", [Use("release"), Run(["scripts/sbom_composition.roc"])]),
	Task("docs-path", [Use("docs"), Run(["scripts/docs_path.roc"])]),
	Task("docs", [Use("docs"), Run(["roc-docs", "build", "--workspace", ".", "--api-entrypoint", "package/main.roc", "--roc-command", "roc", "--pdf-filename", "roc-parser.pdf", "--site-url", "https://lukewilliamboswell.github.io/roc-parser/", "--repository-url", "https://github.com/lukewilliamboswell/roc-parser"])]),
	Task("api-docs", [Use("package"), Run(["roc", "docs", "package/main.roc", "--output=.docs-out/api"])]),
	Task("release-package", [Use("release"), Run(["release-package"])]),
	Task("bundle", [Use("package"), Run(["scripts/bundle.roc"])]),
	Task("examples", [Use("package"), Run(["release-package", "test-examples"])]),
	Task("test-examples-archive", [Use("package"), Run(["release-package", "test-archive"])]),
]

repository_policy = {
	schema_version: 2,
	roots: ["package", "examples", "scripts", "fuzz", "bench", "docs", "README.md", "CONTRIBUTING.md", "SECURITY.md", "AGENTS.md"],
	exclude: ["**/node_modules/**", "bench/compare/rust/target/**", "bench/corpus/**", "**/*requirements.txt", "scripts/tests/data/**"],
	test_roots: ["package"],
	rules: [
		{ id: "parser/spelling", kind: Spelling, include: ["**"] },
		# Include public methods reached through aliases such as Xml.Namespaced and Markup.Name.
		{ id: "parser/aliased_types", kind: PublicDocs, include: ["package/XmlNamespaced.roc", "package/ExpandedName.roc", "package/Diagnostic.roc", "package/SourceExcerpt.roc", "package/Streaming.roc", "package/SvgPath.roc", "package/DomConstruction.roc", "package/InitialNewline.roc", "package/MarkupCore.roc"] },
		{ id: "parser/public_docs", kind: PublicDocs, include: ["package/AsciiDoc.roc", "package/CSV.roc", "package/HTTP.roc", "package/Html.roc", "package/JsonValue.roc", "package/Markdown.roc", "package/Markup.roc", "package/MathML.roc", "package/OFX.roc", "package/Parser.roc", "package/QIF.roc", "package/RocSyntax.roc", "package/Svg.roc", "package/Xml.roc", "package/Yaml.roc"] },
	],
	overrides: [
		{ rule: "parser/spelling", include: ["package/AsciiDoc*.roc"], reason: "Unicode decimal digit category Nd and Asciidoctor tag pattern", changes: { accepted_words: { add: ["nd"] } } },
		{ rule: "parser/spelling", include: ["package/JsonValue.roc", "package/Yaml.roc"], reason: "Escaped characters in quotation examples", changes: { accepted_words: { add: ["caf", "nversion"] } } },
		{ rule: "parser/spelling", include: ["docs/background.adoc"], reason: "Nottingham technical report identifier", changes: { accepted_words: { add: ["nott"] } } },
		{ rule: "parser/spelling", include: ["docs/json.adoc", "docs/examples/combinators-behaviour.roc"], reason: "Deliberately incomplete literal and backtracking example", changes: { accepted_words: { add: ["tru", "abd"] } } },
	],
}
