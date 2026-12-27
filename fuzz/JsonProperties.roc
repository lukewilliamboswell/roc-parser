app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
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
