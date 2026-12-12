app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	parser: "../package/main.roc",
}

import cli.OsStr
import cli.Stderr
import cli.Stdout
import parser.CSV
import parser.Parser
input =
	\\Airplane!,1980,\"Robert Hays,Julie Hagerty\"
	\\Caddyshack,1980,\"Chevy Chase,Rodney Dangerfield,Ted Knight,Michael O'Keefe,Bill Murray\"

MovieInfo : { title : Str, release_year : U64, actors : List(Str) }

main! : List(OsStr) => Try({}, _)
main! = |args| {
	csv_input = args.first().map_ok(OsStr.display) ?? input

	match CSV.rows_parser({ row: movie_info_parser }).parse_str(csv_input) {
		Ok(movies) => {
			movies_string =
				movies
					.map(movie_info_explanation)
					|> Str.join_with("\n")

			n_movies = movies.len().to_str()

			Stdout.line!("${n_movies} movies were found:\n\n${movies_string}\n\nParse success!\n")?
		}

		Err(ParseError(error)) => {
			Stderr.line!("Invalid CSV at ${Str.inspect(error.location)}, ${Str.inspect(error.path)}: ${Str.inspect(error.problem)}")?
		}

	}

	Ok({})
}

movie_info_parser : Parser(CSV.Record, MovieInfo, _)
movie_info_parser =
	CSV.record(|title| |release_year| |actors| { title, release_year, actors })
		.keep(CSV.field(CSV.string({})))
		.keep(CSV.field(CSV.u64({})))
		.keep(CSV.field(CSV.string({}).map(|cell| cell.split_on(","))))

movie_info_explanation : MovieInfo -> Str
movie_info_explanation = |{ title, release_year, actors }| {
	cast = match actors {
		[] => ""
		[actor] => actor
		[.. as others, last] => "${Str.join_with(others, ", ")} and ${last}"
	}
	"The movie '${title}' was released in ${release_year.to_str()} and stars ${cast}"
}

## A malformed year fails the row parser.
expect CSV.rows_parser({ row: movie_info_parser }).parse_str("Example,unknown,Ada").is_err()
