app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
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
