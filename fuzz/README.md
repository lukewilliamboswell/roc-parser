# Property tests

Run a property by name or select a suite such as `Records`.

```sh
blueprint run fuzz -- list
blueprint run fuzz -- smoke csv --runs 200
blueprint run fuzz -- campaign Records --seconds 600
```

Each `*Property.roc` defines a generator, a check and a way to display a
saved input. Each `*Properties.roc` groups related properties with
[roc-star 0.10.0](https://github.com/lukewilliamboswell/roc-star/releases/tag/0.10.0).
The runner builds one executable per suite and selects a property with
`--target`. It runs declared examples before exploring the corpus.

Register new properties in [FuzzPlan](../scripts/src/FuzzPlan.roc).
Keep small starting inputs in `seeds/` and mutation tokens in `dictionaries/`.
Add scheduled properties to the matrix in
[fuzz.yml](../.github/workflows/fuzz.yml) in registry order.

See [Property tests and conformance reviews](../docs/property-testing.adoc)
for replay, minimisation and independent comparisons. Run
`blueprint run scaling` to measure growth across input sizes.
