/** Stdin for one fixture. A call is a leading NUL, then "call:", then the name. */
export function fixtureStdin(fixture) {
	if (typeof fixture.call === "string" && fixture.call !== "") return `\0call:${fixture.name}`;
	return fixture.input;
}

/** Compare one wasm run with a fixture. A crash on undefined is the stub, not a value. */
export function judgeFixture(expected, run) {
	const stdout = run.stdout.trimEnd();
	const stderr = run.stderr.trim();
	if (!run.ok) {
		const blob = `${stdout}\n${stderr}`;
		if (blob.includes("undefined")) {
			return { actual: "undefined", ok: false, why: "The stub is still undefined." };
		}
		const line = stderr.split("\n").find((item) => item.trim() !== "") ?? stdout;
		const actual = line || "The fixture failed.";
		return { actual, ok: false, why: actual };
	}
	if (stdout !== expected.trimEnd()) return { actual: stdout, ok: false, why: "" };
	return { actual: stdout, ok: true, why: "" };
}

/**
 * Run fixtures that have no call against one wasm module. A non-empty call is skipped.
 * The official input runs only after those fixtures pass.
 * A scratch input, when present, runs after that and does not replace the official result.
 * stdout and stderr join the runs that happened, each as "# name" and its stream.
 * compile() returns { ok, wasm } or { ok: false, reason, output, message }.
 * execute(wasm, input) returns { ok, stdout, stderr, ms? }.
 * officialMs is that ms for the official input only.
 */
export async function executeBench(spec, io) {
	const compiled = await io.compile();
	if (!compiled.ok) {
		const output = compiled.output ?? compiled.message ?? "The compile failed.";
		return {
			ok: false,
			reason: compiled.reason ?? "compile",
			output,
			fixtures: [],
			open: spec.open ?? null,
			answer: null,
			scratch: null,
			stdout: "",
			stderr: output,
		};
	}

	const switched = spec.switched === true;
	const runs = [];
	const fixtures = [];
	const callNames = new Set();
	let callIndex = 0;
	for (const fixture of spec.fixtures) {
		const call = typeof fixture.call === "string" && fixture.call !== "";
		if (call && !switched) continue;
		const input = call ? `${callIndex}\n` : switched ? `part\n${fixture.input}` : fixture.input;
		if (call) {
			callNames.add(fixture.name);
			callIndex += 1;
		}
		const run = await io.execute(compiled.wasm, input);
		remember(runs, fixture.name, run);
		fixtures.push({ name: fixture.name, ...judgeFixture(fixture.expected, run) });
	}

	const failed = fixtures.find((fixture) => !fixture.ok && !callNames.has(fixture.name));
	const keptOpen = spec.open && fixtures.some((fixture) => fixture.name === spec.open) ? spec.open : null;
	const open = failed?.name ?? keptOpen ?? fixtures[0]?.name ?? null;
	if (failed) {
		return finish({ ok: true, reason: "fixtures", output: "", fixtures, open, answer: null, scratch: null }, runs);
	}

	let result;
	if (spec.runOfficial === false) {
		result = { ok: true, reason: "ready", output: "", fixtures, open, answer: null };
	} else if (spec.official === null || spec.official === undefined) {
		result = { ok: true, reason: "no-input", output: "", fixtures, open, answer: null };
	} else {
		const officialInput = switched ? `part\n${spec.official}` : spec.official;
		const official = await io.execute(compiled.wasm, officialInput);
		remember(runs, "Official input", official);
		const officialMs = taken(official);
		if (!official.ok) {
			const judged = judgeFixture("", official);
			result = { ok: true, reason: "official", output: judged.why, fixtures, open, answer: null, ...officialMs };
		} else {
			result = {
				ok: true,
				reason: "pass",
				output: "",
				fixtures,
				open,
				answer: official.stdout.trimEnd(),
				...officialMs,
			};
		}
	}
	const scratch = await runScratch(spec, io, compiled.wasm);
	if (scratch) remember(runs, scratch.name, scratch);
	const shown = scratch && { name: scratch.name, answer: scratch.answer, error: scratch.error };
	return finish({ ...result, scratch: shown }, runs);
}

/** The raw scratch body. Absent, or a fixture failure, runs nothing. */
async function runScratch(spec, io, wasm) {
	if (spec.scratch == null) return null;
	const run = await io.execute(wasm, spec.scratch.body);
	if (!run.ok) {
		const judged = judgeFixture("", run);
		return {
			name: spec.scratch.name,
			answer: null,
			error: judged.why,
			stdout: run.stdout ?? "",
			stderr: run.stderr ?? "",
		};
	}
	return {
		name: spec.scratch.name,
		answer: run.stdout.trimEnd(),
		error: "",
		stdout: run.stdout ?? "",
		stderr: run.stderr ?? "",
	};
}

function taken(run) {
	const ms = run?.ms;
	if (typeof ms !== "number" || !Number.isFinite(ms) || ms < 0) return {};
	return { officialMs: ms };
}

function remember(runs, name, run) {
	runs.push({ name, stdout: run.stdout ?? "", stderr: run.stderr ?? "" });
}

function finish(result, runs) {
	return { ...result, stdout: labeledStream(runs, "stdout"), stderr: labeledStream(runs, "stderr") };
}

function labeledStream(runs, field) {
	return runs
		.filter((run) => run[field] !== "")
		.map((run) => `# ${run.name}\n${run[field]}`)
		.join("\n\n");
}
