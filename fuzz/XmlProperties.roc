app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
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
