#!/usr/bin/env roc-stable
app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.29.0/9WyaGWRAjfxQYBS6Q1BkXR3F1mauDvLUzQDaQmLVAWWC.tar.zst",
	roc: "0.1.0",
}

import cli.Cmd
import cli.OsStr
import cli.Path
import cli.Stderr
import cli.Stdout

## Package validation and release dry run with the selected package compiler.
main! = |_args| {
	result = test!()
	match result {
		Ok({}) => Ok({})
		Err(reason) => {
			Stderr.line!(reason)?
			Err(Exit(1))
		}
	}
}

test! = || {
	root = Path.absolute!(".").map_err(|_| "cannot resolve repository root")?
	work = Path.join(root, ".roc-parser-tmp/roc-parser-ci")
	# Only remove the dedicated output directory, never a caller-supplied path.
	run!(["rm", "-rf", Path.display(work)], root)?
	run!(["mkdir", "-p", Path.display(work)], root)?
	for command in [
		["roc", "version"],
		["roc", "check", "package/main.roc"],
		# Compare the package with itself so a private type in a public
		# signature fails here, before it blocks the next patch release.
		["roc", "bump", "--old", "package/main.roc", "--old-version", "1.0.0", "--expect", "1.0.1", "package/main.roc"],
		["roc", "fmt", "--check", "package"],
		["roc", "test", "package/main.roc"],
		["scripts/check_literals.roc"],
	] {
		run!(command, root)?
	}
	# The shared validator's uncached example builds independently verify the
	# assembled bundle. Remove this exception when a reviewed shared validator
	# supports cached checks with source/bundle identity bound to each receipt.
	for args in [["build", "0.0.1-dryrun"], ["test-archive"]] {
		Cmd.new("release-package").args(args.map(OsStr.from_str)).env("RP_COMPILER", "roc").env("RP_OUTPUT", OsStr.from_str(Path.display(Path.join(work, "dist")))).env("RP_DIRECTORY", OsStr.from_str(Path.display(Path.join(work, "logs")))).env("GITHUB_OUTPUT", "").call!().map_err(|_| "shared release dry run failed: ${Str.join_with(args, " ")}")?
	}
	Ok({})
}

run! = |command, cwd| {
	Stdout.line!("+ ${Str.join_with(command, " ")}").map_err(|_| "cannot write command")?
	match command {
		[program, .. as args] => Cmd.new(OsStr.from_str(program)).args(args.map(OsStr.from_str)).cwd(cwd).call!().map_err(|_| "command failed: ${Str.join_with(command, " ")}")
		[] => Err("empty command")
	}
}
