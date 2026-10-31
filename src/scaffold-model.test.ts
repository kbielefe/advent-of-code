import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { loadEnv } from "./env";
import { xaiModel } from "./scaffold-model";

describe("xAI model", () => {
	test("sends the page text to the chat API and does not call the network from this test", async () => {
		const calls: { url: string; init: RequestInit }[] = [];
		const fetchImpl = (async (url: string | URL | Request, init?: RequestInit) => {
			calls.push({ url: String(url), init: init ?? {} });
			return new Response(
				JSON.stringify({ choices: [{ message: { content: "{\"files\":[]}" } }] }),
				{ status: 200, headers: { "content-type": "application/json" } },
			);
		}) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl });
		await expect(complete({ system: "rules", user: "stored page" })).resolves.toBe('{"files":[]}');
		expect(calls).toHaveLength(1);
		expect(calls[0]?.url).toBe("https://api.x.ai/v1/chat/completions");
		const headers = new Headers(calls[0]?.init.headers);
		expect(headers.get("authorization")).toBe("Bearer secret-key");
		const body = JSON.parse(String(calls[0]?.init.body)) as {
			model: string;
			messages: { role: string; content: string }[];
		};
		expect(body.model).toBe("grok-4.7");
		expect(body.messages).toEqual([
			{ role: "system", content: "rules" },
			{ role: "user", content: "stored page" },
		]);
	});
});

describe("env file", () => {
	test("fills an unset key and leaves one that is already set", () => {
		const dir = mkdtempSync(join(tmpdir(), "aoc-env-"));
		const file = join(dir, ".env");
		const previous = process.env.XAI_API_KEY;
		const other = process.env.AOC_ENV_TEST;
		delete process.env.AOC_ENV_TEST;
		process.env.XAI_API_KEY = "already";
		try {
			writeFileSync(file, "XAI_API_KEY=from-file\nAOC_ENV_TEST=from-file\n");
			loadEnv(file);
			expect(process.env.XAI_API_KEY).toBe("already");
			expect(process.env.AOC_ENV_TEST).toBe("from-file");
		} finally {
			if (previous === undefined) delete process.env.XAI_API_KEY;
			else process.env.XAI_API_KEY = previous;
			if (other === undefined) delete process.env.AOC_ENV_TEST;
			else process.env.AOC_ENV_TEST = other;
			rmSync(dir, { recursive: true, force: true });
		}
	});
});
