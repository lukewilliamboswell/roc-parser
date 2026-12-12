app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst",
}
import star.Star
import JsonRawProperty
import JsonOptionsProperty
import JsonRoundtripProperty
import JsonStreamProperty

target = Star.suite([
	JsonRawProperty.target,
	JsonOptionsProperty.target,
	JsonRoundtripProperty.target,
	JsonStreamProperty.target,
])
