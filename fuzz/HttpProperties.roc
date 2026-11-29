app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import HttpRequestProperty
import HttpResponseProperty
import HttpRawProperty
import HttpRoundtripProperty
import HttpSmugglingProperty
import HttpStreamProperty
import HttpStreamCeilingsProperty

target = Star.suite([
	HttpRequestProperty.target,
	HttpResponseProperty.target,
	HttpRawProperty.target,
	HttpRoundtripProperty.target,
	HttpSmugglingProperty.target,
	HttpStreamProperty.target,
	HttpStreamCeilingsProperty.target,
])
