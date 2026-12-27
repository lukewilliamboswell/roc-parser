app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
}
import star.Star
import AsciidocRawProperty
import AsciidocStructuredProperty
import MarkdownDocumentProperty
import MarkdownBlocksProperty
import MarkdownRefdefsProperty
import MarkdownInlineProperty
import MarkdownInlineAstProperty
import MarkdownInlinePathologicalProperty
import YamlProperty
import YamlRawProperty
import YamlSourceProperty
import YamlRoundtripProperty
import YamlBlockProperty

target = Star.suite([
	AsciidocRawProperty.target,
	AsciidocStructuredProperty.target,
	MarkdownDocumentProperty.target,
	MarkdownBlocksProperty.target,
	MarkdownRefdefsProperty.target,
	MarkdownInlineProperty.target,
	MarkdownInlineAstProperty.target,
	MarkdownInlinePathologicalProperty.target,
	YamlProperty.target,
	YamlRawProperty.target,
	YamlSourceProperty.target,
	YamlRoundtripProperty.target,
	YamlBlockProperty.target,
])
