app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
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
