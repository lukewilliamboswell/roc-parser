app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import SvgPathProperty
import SvgRawProperty
import MathmlRawProperty
import HtmlRawProperty
import MarkupSourceProperty
import DomConstructionProperty
import MarkupStructuredProperty
import MarkupLimitsProperty
import MarkupSegmentsProperty

target = Star.suite([
	SvgPathProperty.target,
	SvgRawProperty.target,
	MathmlRawProperty.target,
	HtmlRawProperty.target,
	MarkupSourceProperty.target,
	DomConstructionProperty.target,
	MarkupStructuredProperty.target,
	MarkupLimitsProperty.target,
	MarkupSegmentsProperty.target,
])
