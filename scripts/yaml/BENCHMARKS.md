# YAML benchmarks

Use the [benchmark guide](../../docs/benchmarks.adoc) to compare YAML
parsers across languages and the [performance guide](../../docs/performance.adoc)
to choose input shapes and memory measurements.

To compare two revisions of roc-parser, run
`python3 scripts/bench_yaml.py --parser-root path/to/package` for each revision
with the same compiler. Keep `--sizes` and `--only` the same across runs.
Add `--allocations` to count allocation calls.
