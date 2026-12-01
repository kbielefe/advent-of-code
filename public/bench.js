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
 * Run every fixture against one wasm module. The official input runs only after a full pass.
 * A scratch input, when present, runs after that and does not replace the official result.
 * compile() returns { ok, wasm } or { ok: false, reason, output, message }.
 * execute(wasm, input) returns { ok, stdout, stderr }.
 */
export async function executeBench(spec, io) {
	const compiled = await io.compile();
	if (!compiled.ok) {
		return {
			ok: false,
			reason: compiled.reason ?? "compile",
			output: compiled.output ?? compiled.message ?? "The compile failed.",
			fixtures: [],
			open: spec.open ?? null,
			answer: null,
			scratch: null,
		};
	}

	const fixtures = [];
	for (const fixture of spec.fixtures) {
		const run = await io.execute(compiled.wasm, fixtureStdin(fixture));
		fixtures.push({ name: fixture.name, ...judgeFixture(fixture.expected, run) });
	}

	const failed = fixtures.find((fixture) => !fixture.ok);
	const keptOpen = spec.open && fixtures.some((fixture) => fixture.name === spec.open) ? spec.open : null;
	const open = failed?.name ?? keptOpen ?? fixtures[0]?.name ?? null;
	if (failed) {
		return { ok: true, reason: "fixtures", output: "", fixtures, open, answer: null, scratch: null };
	}

	let result;
	if (spec.runOfficial === false) {
		result = { ok: true, reason: "ready", output: "", fixtures, open, answer: null };
	} else if (spec.official === null || spec.official === undefined) {
		result = { ok: true, reason: "no-input", output: "", fixtures, open, answer: null };
	} else {
		const official = await io.execute(compiled.wasm, spec.official);
		if (!official.ok) {
			const judged = judgeFixture("", official);
			result = { ok: true, reason: "official", output: judged.why, fixtures, open, answer: null };
		} else {
			result = { ok: true, reason: "pass", output: "", fixtures, open, answer: official.stdout.trimEnd() };
		}
	}
	return { ...result, scratch: await runScratch(spec, io, compiled.wasm) };
}

/** The raw scratch body. Absent, or a fixture failure, runs nothing. */
async function runScratch(spec, io, wasm) {
	if (spec.scratch == null) return null;
	const run = await io.execute(wasm, spec.scratch.body);
	if (!run.ok) {
		const judged = judgeFixture("", run);
		return { name: spec.scratch.name, answer: null, error: judged.why };
	}
	return { name: spec.scratch.name, answer: run.stdout.trimEnd(), error: "" };
}
