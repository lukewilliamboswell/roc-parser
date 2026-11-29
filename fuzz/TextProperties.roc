app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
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
