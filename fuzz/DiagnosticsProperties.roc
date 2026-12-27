app [target] {
	parser: "../package/main.roc",
	star: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst",
}
import star.Star
import DiagnosticLifetimesProperty

target = Star.suite([
	DiagnosticLifetimesProperty.target,
])
