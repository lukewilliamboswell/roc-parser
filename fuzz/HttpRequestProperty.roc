import star.Fuzz
import HttpCheck

## Arbitrary text must parse or fail cleanly as a request, and every parsed
## request must satisfy the invariants in fuzz/HttpCheck.roc (prefix
## consumption, field syntax, canonical re-serialization, pipelining and
## truncation).
test : Str -> Fuzz.Outcome
test = |input| {
	HttpCheck.check_request(input.to_utf8())
	Fuzz.keep
}

property_target = Fuzz.target_with({
	examples: [],
	name: "http-request",
	generator: Fuzz.str,
	test,
	show: |input| HttpCheck.show(input.to_utf8()),
})

HttpRequestProperty :: [].{
	target = property_target
}
