#!/usr/bin/env roc

app [main!] {
	cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
	roc: "0.1.0",
}

import cli.Stderr
import cli.Stdin
import cli.Stdout

main! = |args| {
	match run!(args) {
		Ok({}) => Ok({})
		Err(err) => Err(err)
	}
}

run! = |_args| {
	input = Str.from_utf8(Stdin.read_to_end!()?)?.trim()

	container_ids = input
		.split_on("\n")
		.map_try(|line|
			U64.from_str(line).map_err(|_err| FailedToParseContainerId(line)))?

	container_id_freqs = container_ids.fold(
		Dict.empty(),
		|freqs, id| freqs.insert(id, freqs.get(id).ok_or(0) + 1),
	)

	bottom_three = List.from_iter(container_id_freqs.iter())
		.sort_by(|(_id, freq)| freq)
		.map(|(id, _freq)| id)
		.take_first(3)

	Stderr.line!("bottom three: ${Str.inspect(bottom_three)}")?

	solution = bottom_three.fold(1, |x, y| x * y)

	Stdout.line!("${solution.to_str()}")?

	Ok({})
}
