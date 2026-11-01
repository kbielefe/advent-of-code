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
		return { ok: true, reason: "fixtures", output: "", fixtures, open, answer: null };
	}
	if (spec.runOfficial === false) {
		return { ok: true, reason: "ready", output: "", fixtures, open, answer: null };
	}
	if (spec.official === null || spec.official === undefined) {
		return { ok: true, reason: "no-input", output: "", fixtures, open, answer: null };
	}

	const official = await io.execute(compiled.wasm, spec.official);
	if (!official.ok) {
		const judged = judgeFixture("", official);
		return { ok: true, reason: "official", output: judged.why, fixtures, open, answer: null };
	}
	return { ok: true, reason: "pass", output: "", fixtures, open, answer: official.stdout.trimEnd() };
}
