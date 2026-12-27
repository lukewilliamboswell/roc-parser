app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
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
