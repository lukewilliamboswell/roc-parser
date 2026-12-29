#!/usr/bin/env roc-stable
app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.29.0/9WyaGWRAjfxQYBS6Q1BkXR3F1mauDvLUzQDaQmLVAWWC.tar.zst",
	roc: "0.1.0",
	weaver: "https://github.com/lukewilliamboswell/weaver/releases/download/0.11.0/7CdYzjBAJmprmnK45oTpmH6BXt76ZASN2Ck5uZQEoWsK.tar.zst",
}

import cli.Cmd
import src/CommandLine
import weaver.Cli
import cli.OsStr
import cli.Path
import cli.Stdout
import cli.Stderr

main! = |raw| {
	args = match Cli.parse_or_display_message(CommandLine.scaling, raw, OsStr.to_raw) {
		Ok(parsed) => parsed
		Err(Help(message)) | Err(Version(message)) => return Stdout.line!(message)
		Err(InvalidUsage(message)) => {
			Stderr.line!(message)?
			return Err(Exit(2))
		}
	}
	suites = ["combinators", "formats", "streaming"]
	name = args.first() ?? "all"
	smoke = name == "smoke"
	if smoke and args.len() > 1 {
		Stderr.line!("Smoke uses fixed inputs. Choose a suite or all to pass benchmark options.")?
		return Err(Exit(2))
	}
	if !smoke and name != "all" and !suites.contains(name) {
		Stderr.line!("Unknown suite ${name}. Choose ${Str.join_with(suites, ", ")}, smoke or all.")?
		return Err(Exit(2))
	}
	directory = ".roc-parser-tmp/workloads"
	Path.create_all!(Path.utf8(directory))?
	var $failed = []
	for suite in suites {
		if smoke or name == "all" or name == suite {
			build = if (smoke) ["--opt=dev"] else ["--opt=speed", "--debug"]
			suffix = if (smoke) "smoke" else "bench"
			program = "${directory}/${suite}-${suffix}"
			source = "bench/workloads/${suite}.roc"
			Stdout.line!("== ${suite}")?
			Cmd.new("roc-stable").args(["build"].concat(build).concat([source, "--output=${program}"]).map(OsStr.from_str)).call!()?
			flags = if smoke {
				["bench", "--sizes=32", "--min-runs=1", "--max-runs=1", "--no-cpu", "--no-allocs", "--fail-on=none", "--timeout=30", "--output=${directory}/${suite}-smoke-report"]
			} else {
				["bench", "--no-cpu", "--min-time=0.05", "--fail-on=super-linear", "--output=${directory}/${suite}"].concat(args.drop_first(1))
			}
			if Cmd.new(OsStr.from_str(program)).args(flags.map(OsStr.from_str)).call!().is_err() {
				$failed = $failed.append(suite)
			}
		}
	}
	if !$failed.is_empty() {
		Stderr.line!("Scaling checks failed for ${Str.join_with($failed, ", ")}")?
		return Err(Exit(1))
	}
	Ok({})
}
