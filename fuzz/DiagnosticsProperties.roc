app [target] {
	parser: "../package/main.roc",
	star: platform "../../roc-fuzz/platform/main.roc",
}
import star.Star
import DiagnosticLifetimesProperty

target = Star.suite([
	DiagnosticLifetimesProperty.target,
])
