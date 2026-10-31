import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { SpanStatusCode, trace } from "@opentelemetry/api";
import { InMemorySpanExporter, SimpleSpanProcessor, TracerProvider } from "@opentelemetry/sdk-trace";
import { describe, expect, test } from "vitest";
import { loadEnv } from "./env";
import { CHAT_TIMEOUT_MS, xaiModel } from "./scaffold-model";

const spans = new InMemorySpanExporter();
trace.setGlobalTracerProvider(new TracerProvider({ spanProcessors: [new SimpleSpanProcessor({ exporter: spans })] }));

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

	test("records the chat call without the prompt, the page, or the key", async () => {
		spans.reset();
		const fetchImpl = (async () =>
			new Response(
				JSON.stringify({
					id: "resp-1",
					model: "grok-4.7",
					choices: [{ finish_reason: "stop", message: { content: "{\"files\":[]}" } }],
					usage: {
						prompt_tokens: 11,
						completion_tokens: 7,
						completion_tokens_details: { reasoning_tokens: 3 },
					},
				}),
				{ status: 200, headers: { "content-type": "application/json" } },
			)) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(complete({ system: "rules-SENTINEL", user: "stored-page-SENTINEL" })).resolves.toBe('{"files":[]}');
		const span = spans.getFinishedSpans().find((item) => item.name === "chat grok-4.7");
		expect(span).toBeDefined();
		expect(span?.attributes).toMatchObject({
			"gen_ai.operation.name": "chat",
			"gen_ai.provider.name": "xai",
			"gen_ai.request.model": "grok-4.7",
			"gen_ai.response.model": "grok-4.7",
			"gen_ai.response.id": "resp-1",
			"gen_ai.response.finish_reasons": ["stop"],
			"gen_ai.usage.input_characters": "rules-SENTINEL".length + "stored-page-SENTINEL".length,
			"gen_ai.usage.output_characters": "{\"files\":[]}".length,
			"gen_ai.usage.input_tokens": 11,
			"gen_ai.usage.output_tokens": 7,
			"gen_ai.usage.reasoning_tokens": 3,
			"http.response.status_code": 200,
			"server.address": "api.x.ai",
		});
		const dumped = JSON.stringify({ attributes: span?.attributes, status: span?.status, events: span?.events });
		expect(dumped).not.toContain("secret-key-SENTINEL");
		expect(dumped).not.toContain("rules-SENTINEL");
		expect(dumped).not.toContain("stored-page-SENTINEL");
	});

	test("records a failed chat status without the response body", async () => {
		spans.reset();
		const fetchImpl = (async () =>
			new Response("key echoed secret-key-SENTINEL and rules-SENTINEL", { status: 401 })) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(complete({ system: "rules-SENTINEL", user: "stored-page-SENTINEL" })).rejects.toThrow(
			"The model request failed (401).",
		);
		const span = spans.getFinishedSpans().find((item) => item.name === "chat grok-4.7");
		expect(span?.status.code).toBe(SpanStatusCode.ERROR);
		expect(span?.attributes["http.response.status_code"]).toBe(401);
		expect(span?.attributes["error.type"]).toBe("HTTP 401");
		const dumped = JSON.stringify({ attributes: span?.attributes, status: span?.status, events: span?.events });
		expect(dumped).not.toContain("secret-key-SENTINEL");
		expect(dumped).not.toContain("rules-SENTINEL");
		expect(dumped).not.toContain("key echoed");
	});

	test("keeps a scaffold chat open long enough for a reasoning model", () => {
		expect(CHAT_TIMEOUT_MS).toBe(10 * 60 * 1000);
	});

	test("says when the model took too long", async () => {
		const fetchImpl = ((_url: string, init?: RequestInit) =>
			new Promise((_resolve, reject) => {
				init?.signal?.addEventListener("abort", () => {
					reject(init.signal?.reason);
				});
			})) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl, timeoutMs: 20 });
		await expect(complete({ system: "rules", user: "stored page" })).rejects.toThrow("The model took too long.");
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
