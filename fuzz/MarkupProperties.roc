app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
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
