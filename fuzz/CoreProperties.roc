app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import ParserCombinatorsProperty
import ValidateProperty
import StringPrimitivesProperty
import ByteScanProperty
import RocSyntaxRawProperty
import RocSyntaxStructuredProperty
import RocSyntaxSpansProperty
import RocSyntaxSpanModelProperty

target = Star.suite([
	ParserCombinatorsProperty.target,
	ValidateProperty.target,
	StringPrimitivesProperty.target,
	ByteScanProperty.target,
	RocSyntaxRawProperty.target,
	RocSyntaxStructuredProperty.target,
	RocSyntaxSpansProperty.target,
	RocSyntaxSpanModelProperty.target,
])
