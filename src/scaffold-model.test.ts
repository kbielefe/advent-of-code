import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { logs, SpanStatusCode, trace } from "@opentelemetry/api";
import { InMemoryLogRecordExporter, LoggerProvider, SimpleLogRecordProcessor } from "@opentelemetry/sdk-logs";
import { InMemorySpanExporter, SimpleSpanProcessor, TracerProvider } from "@opentelemetry/sdk-trace";
import { describe, expect, test, vi } from "vitest";
import { loadEnv } from "./env";
import { CHAT_TIMEOUT_MS, STREAM_LOG_MS, chatLimits, xaiImagine, xaiModel } from "./scaffold-model";

const spans = new InMemorySpanExporter();
trace.setGlobalTracerProvider(new TracerProvider({ spanProcessors: [new SimpleSpanProcessor({ exporter: spans })] }));
const logExport = new InMemoryLogRecordExporter();
logs.setGlobalLoggerProvider(new LoggerProvider({ processors: [new SimpleLogRecordProcessor({ exporter: logExport })] }));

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
			stream?: boolean;
			stream_options?: { include_usage?: boolean };
			messages: { role: string; content: string }[];
		};
		expect(body.model).toBe("grok-4.7");
		expect(body.stream).toBe(true);
		expect(body.stream_options).toEqual({ include_usage: true });
		expect(body.messages).toEqual([
			{ role: "system", content: "rules" },
			{ role: "user", content: "stored page" },
		]);
	});

	test("records the full prompt and response and leaves out the key", async () => {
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
		const span = spans.getFinishedSpans().find((item) => item.name === "workshop chat grok-4.7");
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
		expect(chatMessages(span, "gen_ai.input.messages")).toEqual([
			{ role: "system", content: "rules-SENTINEL" },
			{ role: "user", content: "stored-page-SENTINEL" },
		]);
		expect(chatMessages(span, "gen_ai.output.messages")).toEqual([{ role: "assistant", content: '{"files":[]}' }]);
		const dumped = JSON.stringify({ attributes: span?.attributes, status: span?.status, events: span?.events });
		expect(dumped).not.toContain("secret-key-SENTINEL");
	});

	test("records a failed chat status without the response body", async () => {
		spans.reset();
		const fetchImpl = (async () =>
			new Response("key echoed secret-key-SENTINEL and rules-SENTINEL", { status: 401 })) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(complete({ system: "rules-SENTINEL", user: "stored-page-SENTINEL" })).rejects.toThrow(
			"The model request failed (401).",
		);
		const span = spans.getFinishedSpans().find((item) => item.name === "workshop chat grok-4.7");
		expect(span?.status.code).toBe(SpanStatusCode.ERROR);
		expect(span?.attributes["http.response.status_code"]).toBe(401);
		expect(span?.attributes["error.type"]).toBe("HTTP 401");
		expect(chatMessages(span, "gen_ai.input.messages")).toEqual([
			{ role: "system", content: "rules-SENTINEL" },
			{ role: "user", content: "stored-page-SENTINEL" },
		]);
		expect(span?.attributes["gen_ai.output.messages"]).toBeUndefined();
		const dumped = JSON.stringify({ attributes: span?.attributes, status: span?.status, events: span?.events });
		expect(dumped).not.toContain("secret-key-SENTINEL");
		expect(dumped).not.toContain("key echoed");
	});

	test("keeps a scaffold chat open long enough for a reasoning model", () => {
		expect(CHAT_TIMEOUT_MS).toBe(10 * 60 * 1000);
	});

	test("keeps undici from closing a quiet stream at its 300 second default", () => {
		expect(STREAM_LOG_MS).toBe(15_000);
		expect(chatLimits(CHAT_TIMEOUT_MS)).toEqual({
			headersTimeout: CHAT_TIMEOUT_MS,
			bodyTimeout: CHAT_TIMEOUT_MS,
			connectTimeout: 30_000,
		});
	});

	test("streams thinking to the page and keeps it out of the trace", async () => {
		spans.reset();
		logExport.reset();
		const progress: { phase: string; thinking?: string; written?: number }[] = [];
		const fetchImpl = (async () =>
			new Response(
				[
					`data: ${JSON.stringify({ choices: [{ delta: { reasoning_content: "Count the rows." } }] })}\n\n`,
					`data: ${JSON.stringify({
						id: "resp-1",
						model: "grok-4.7",
						choices: [{ finish_reason: "stop", delta: { content: '{"files":[]}' } }],
						usage: { prompt_tokens: 11, completion_tokens: 7, completion_tokens_details: { reasoning_tokens: 3 } },
					})}\n\n`,
					"data: [DONE]\n\n",
				].join(""),
				{ status: 200, headers: { "content-type": "text/event-stream" } },
			)) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(complete({ system: "rules-SENTINEL", user: "stored-page-SENTINEL" }, (update) => progress.push(update))).resolves.toBe(
			'{"files":[]}',
		);
		expect(progress).toEqual([
			{ phase: "connected" },
			{ phase: "thinking", thinking: "Count the rows." },
			{ phase: "writing", written: '{"files":[]}'.length },
		]);
		const span = spans.getFinishedSpans().find((item) => item.name === "workshop chat grok-4.7");
		expect(span?.attributes).toMatchObject({
			"gen_ai.request.stream": true,
			"scaffold.stream.phase": "writing",
			"scaffold.stream.chunks": 2,
			"scaffold.stream.reasoning_characters": "Count the rows.".length,
			"scaffold.stream.content_characters": '{"files":[]}'.length,
			"gen_ai.usage.reasoning_tokens": 3,
		});
		expect(span?.events.some((event) => event.name === "scaffold.stream.first_chunk")).toBe(true);
		expect(chatMessages(span, "gen_ai.input.messages")).toEqual([
			{ role: "system", content: "rules-SENTINEL" },
			{ role: "user", content: "stored-page-SENTINEL" },
		]);
		expect(chatMessages(span, "gen_ai.output.messages")).toEqual([{ role: "assistant", content: '{"files":[]}' }]);
		const dumped = JSON.stringify({
			attributes: span?.attributes,
			events: span?.events,
			logs: logExport.getFinishedLogRecords().map((record) => ({ body: record.body, attributes: record.attributes })),
		});
		expect(dumped).not.toContain("Count the rows.");
		expect(dumped).not.toContain("secret-key-SENTINEL");
		expect(dumped).toContain("chat grok-4.7 writing 2 chunks");
		const logs = JSON.stringify(
			logExport.getFinishedLogRecords().map((record) => ({ body: record.body, attributes: record.attributes })),
		);
		expect(logs).not.toContain("rules-SENTINEL");
		expect(logs).not.toContain("stored-page-SENTINEL");
		expect(logs).not.toContain("Count the rows.");
		expect(logs).not.toContain('{"files":[]}');
	});

	test("logs that the model has not sent headers yet", async () => {
		logExport.reset();
		vi.useFakeTimers();
		let release: (response: Response) => void = () => {};
		const fetchImpl = (() =>
			new Promise<Response>((resolve) => {
				release = resolve;
			})) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl, logIntervalMs: 15_000 });
		const pending = complete({ system: "rules", user: "stored page" });
		try {
			await vi.advanceTimersByTimeAsync(15_000);
			expect(logExport.getFinishedLogRecords().map((record) => record.body)).toContain("chat grok-4.7 headers 0 chunks");
			release(
				new Response(JSON.stringify({ choices: [{ message: { content: "{\"files\":[]}" } }] }), {
					status: 200,
					headers: { "content-type": "application/json" },
				}),
			);
			await vi.advanceTimersByTimeAsync(0);
			await pending;
		} finally {
			vi.useRealTimers();
		}
	});

	test("says when the connection closed before any headers", async () => {
		spans.reset();
		const cause = new Error("Headers Timeout Error");
		cause.name = "HeadersTimeoutError";
		(cause as { code?: string }).code = "UND_ERR_HEADERS_TIMEOUT";
		const error = new TypeError("fetch failed");
		(error as { cause?: unknown }).cause = cause;
		const fetchImpl = (async () => {
			throw error;
		}) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(complete({ system: "rules-SENTINEL", user: "stored-page-SENTINEL" })).rejects.toThrow(
			"The model sent no response before the connection gave up.",
		);
		const span = spans.getFinishedSpans().find((item) => item.name === "workshop chat grok-4.7");
		expect(span?.attributes["error.type"]).toBe("HeadersTimeout");
		expect(chatMessages(span, "gen_ai.input.messages")).toEqual([
			{ role: "system", content: "rules-SENTINEL" },
			{ role: "user", content: "stored-page-SENTINEL" },
		]);
		expect(span?.attributes["gen_ai.output.messages"]).toBeUndefined();
		const dumped = JSON.stringify({ attributes: span?.attributes, status: span?.status, events: span?.events });
		expect(dumped).not.toContain("secret-key-SENTINEL");
		expect(dumped).not.toContain("fetch failed");
	});

	test("says when the model stops sending updates", async () => {
		const cause = new Error("Body Timeout Error");
		cause.name = "BodyTimeoutError";
		(cause as { code?: string }).code = "UND_ERR_BODY_TIMEOUT";
		const error = new TypeError("fetch failed");
		(error as { cause?: unknown }).cause = cause;
		const fetchImpl = (async () => {
			throw error;
		}) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl });
		await expect(complete({ system: "rules", user: "stored page" })).rejects.toThrow("The model stopped sending updates.");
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

	test("keeps a stream that sends inside the idle window", async () => {
		vi.useFakeTimers();
		const timeoutMs = 1_000;
		const encoder = new TextEncoder();
		const pieces = [
			`data: ${JSON.stringify({ choices: [{ delta: { content: "one" } }] })}\n\n`,
			`data: ${JSON.stringify({ choices: [{ delta: { content: "two" } }] })}\n\n`,
			"data: [DONE]\n\n",
		];
		let sent = 0;
		const stream = new ReadableStream<Uint8Array>({
			pull(controller) {
				if (sent >= pieces.length) {
					controller.close();
					return;
				}
				const piece = pieces[sent] ?? "";
				sent += 1;
				return new Promise((resolve) => {
					setTimeout(() => {
						controller.enqueue(encoder.encode(piece));
						resolve();
					}, timeoutMs - 100);
				});
			},
		});
		const fetchImpl = (async () =>
			new Response(stream, { status: 200, headers: { "content-type": "text/event-stream" } })) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl, timeoutMs, logIntervalMs: 60_000 });
		const pending = complete({ system: "rules", user: "stored page" });
		try {
			await vi.advanceTimersByTimeAsync(timeoutMs - 100);
			await vi.advanceTimersByTimeAsync(timeoutMs - 100);
			await vi.advanceTimersByTimeAsync(timeoutMs - 100);
			await expect(pending).resolves.toBe("onetwo");
		} finally {
			vi.useRealTimers();
		}
	});

	test("aborts a stream that goes quiet", async () => {
		spans.reset();
		vi.useFakeTimers();
		const timeoutMs = 1_000;
		const encoder = new TextEncoder();
		const stream = new ReadableStream<Uint8Array>({
			start(controller) {
				controller.enqueue(
					encoder.encode(`data: ${JSON.stringify({ choices: [{ delta: { content: "a" } }] })}\n\n`),
				);
			},
			pull() {
				return new Promise(() => {});
			},
		});
		const fetchImpl = (async () =>
			new Response(stream, { status: 200, headers: { "content-type": "text/event-stream" } })) as typeof fetch;
		const complete = xaiModel({ apiKey: "secret-key", fetch: fetchImpl, timeoutMs, logIntervalMs: 60_000 });
		const pending = complete({ system: "rules", user: "stored page" });
		const settled = expect(pending).rejects.toThrow("The model took too long.");
		try {
			await vi.advanceTimersByTimeAsync(0);
			await vi.advanceTimersByTimeAsync(timeoutMs);
			await settled;
			const span = spans.getFinishedSpans().find((item) => item.name === "workshop chat grok-4.7");
			expect(chatMessages(span, "gen_ai.input.messages")).toEqual([
				{ role: "system", content: "rules" },
				{ role: "user", content: "stored page" },
			]);
			expect(chatMessages(span, "gen_ai.output.messages")).toEqual([{ role: "assistant", content: "a" }]);
		} finally {
			vi.useRealTimers();
		}
	});
});

describe("xAI image", () => {
	test("asks for a square 1k medium still and returns the image bytes", async () => {
		spans.reset();
		const calls: { url: string; init: RequestInit }[] = [];
		const fetchImpl = (async (url: string | URL | Request, init?: RequestInit) => {
			calls.push({ url: String(url), init: init ?? {} });
			return new Response(JSON.stringify({ data: [{ b64_json: "aW1hZ2U=", mime_type: "image/jpeg" }] }), {
				status: 200,
				headers: { "content-type": "application/json" },
			});
		}) as typeof fetch;
		const imagine = xaiImagine({ apiKey: "secret-key-SENTINEL", fetch: fetchImpl });
		await expect(imagine({ prompt: "A quiet courtyard." })).resolves.toBe("aW1hZ2U=");
		expect(calls).toHaveLength(1);
		expect(calls[0]?.url).toBe("https://api.x.ai/v1/images/generations");
		const headers = new Headers(calls[0]?.init.headers);
		expect(headers.get("authorization")).toBe("Bearer secret-key-SENTINEL");
		expect(JSON.parse(String(calls[0]?.init.body))).toEqual({
			model: "grok-imagine-image-2.0",
			prompt: "A quiet courtyard.",
			aspect_ratio: "1:1",
			resolution: "1k",
			quality: "medium",
			response_format: "b64_json",
			n: 1,
		});
		const span = spans.getFinishedSpans().find((item) => item.name === "workshop image grok-imagine-image-2.0");
		expect(span?.attributes).toMatchObject({
			"gen_ai.operation.name": "image",
			"gen_ai.provider.name": "xai",
			"gen_ai.request.model": "grok-imagine-image-2.0",
			"http.response.status_code": 200,
			"gen_ai.usage.output_characters": "aW1hZ2U=".length,
		});
		expect(JSON.stringify(span?.attributes)).not.toContain("secret-key-SENTINEL");
		expect(chatMessages(span, "gen_ai.input.messages")).toEqual([{ role: "user", content: "A quiet courtyard." }]);
	});

	test("reports a failed picture request", async () => {
		const fetchImpl = (async () => new Response("no", { status: 503 })) as typeof fetch;
		const imagine = xaiImagine({ apiKey: "secret-key", fetch: fetchImpl });
		await expect(imagine({ prompt: "A quiet courtyard." })).rejects.toThrow("The picture request failed (503).");
	});
});

function chatMessages(span: { attributes: Record<string, unknown> } | undefined, key: string): unknown {
	const raw = span?.attributes[key];
	expect(typeof raw).toBe("string");
	return JSON.parse(String(raw));
}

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
