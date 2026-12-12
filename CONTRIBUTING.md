# Contributing to roc-parser

Report bugs and discuss API or syntax changes in the
[issue tracker](https://github.com/lukewilliamboswell/roc-parser/issues).
Include the package version, `roc version` and the smallest failing input.
Follow [SECURITY.md](SECURITY.md) for private vulnerability reports.

Follow the [development setup](docs/contributing.adoc) to install the CI
compiler, Blueprint and Python. From the repository root, run the same checks
as the pull request's `check` job.

```sh
blueprint run check
```

For a shorter iteration, select a section or property.

```sh
blueprint run check -- --list
blueprint run check -- scripts package
blueprint run fuzz -- smoke yaml-source
```

See [Property testing](docs/property-testing.adoc) to reproduce a failure,
[Add a format](docs/adding-a-format.adoc) for a new parser and
[Maintenance](docs/maintaining.adoc) for tooling and release instructions.

Sign your commits and include tests and documentation for changed behaviour.
Contributions use the [Universal Permissive License v1.0](LICENSE).
