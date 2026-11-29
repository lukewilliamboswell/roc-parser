app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import JsonStreamCeilingsProperty

# The combined suite crashes in lir_gen on nightly-2026-11-19-54c51c9.
# Keep these allocation ceilings specialized: the unspecialized build exceeds
# the one-byte record-array reader's ceiling.
# Rejoin JsonProperties when its specialized build passes all properties.
target = Star.suite([JsonStreamCeilingsProperty.target])
