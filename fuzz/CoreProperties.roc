app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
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
