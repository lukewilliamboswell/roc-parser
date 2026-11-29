app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import XmlProperty
import XmlRawProperty
import XmlRoundtripProperty
import XmlMalformedProperty
import XmlReaderProperty
import XmlStreamProperty
import XmlStreamCeilingsProperty
import XmlLimitsProperty
import XmlCeilingsProperty
import XmlnsRawProperty
import XmlnsRoundtripProperty

target = Star.suite([
	XmlProperty.target,
	XmlRawProperty.target,
	XmlRoundtripProperty.target,
	XmlMalformedProperty.target,
	XmlReaderProperty.target,
	XmlStreamProperty.target,
	XmlStreamCeilingsProperty.target,
	XmlLimitsProperty.target,
	XmlCeilingsProperty.target,
	XmlnsRawProperty.target,
	XmlnsRoundtripProperty.target,
])
