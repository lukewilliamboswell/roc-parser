# tag::header[]
app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../../package/main.roc",
}
# end::header[]

# tag::body[]
import cli.Stdout
import parser.CSV

Planet : { name : Str, moons : U64 }

input =
	\\name,moons
	\\Mercury,0
	\\Earth,1
	\\Mars,2

planets : Str -> Try(List(Planet), [InvalidCsv(CSV.Error)])
planets = |text| CSV.decode_str(text, {})

describe : Str -> Str
describe = |text| match planets(text) {
	Ok(rows) => {
		lines = rows.map(
			|{ name, moons }| {
				unit = if (moons == 1) "moon" else "moons"
				"${name}: ${moons.to_str()} ${unit}"
			},
		)
		Str.join_with(lines, "\n")
	}
	Err(InvalidCsv(error)) => match error.problem {
		MissingRequiredField(name) => "no ${name} column"
		_ => "${Str.inspect(error.location)}: ${Str.inspect(error.problem)}"
	}
}

main! = |_args| Stdout.line!(describe(input))
# end::body[]

## The README example decodes a numeric field.
expect planets("name,moons\nMars,2")? == [{ name: "Mars", moons: 2 }]

## A missing column is reported by name.
expect describe("name,count\nMars,2") == "no moons column"

## The location of a conversion error includes the header row.
expect match planets("name,moons\nMercury,0\nEarth,1\nMars,two") {
	Err(InvalidCsv({ location: Text({ line: 4, .. }), problem: ExpectedValue({ expected: U64, .. }), .. })) => True
	_ => False
}
