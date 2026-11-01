import { SpanKind, SpanStatusCode, type Span } from "@opentelemetry/api";
import { Agent, fetch as undiciFetch, type RequestInit as UndiciRequestInit } from "undici";
import {
  noteChatError,
  observeChat,
  recordChatInput,
  recordChatOutput,
  recordChatUsage,
  recordStreamProgress,
  withSpan,
  type StreamLive,
} from "./telemetry";

export type ModelInput = {
  system: string;
  user: string;
  signal?: AbortSignal;
};

/** A step the page can show while the model is still working. The scaffold text itself is not a step. */
export type ModelProgress = {
  phase: "connected" | "thinking" | "writing";
  thinking?: string;
  written?: number;
};

export type ModelComplete = (input: ModelInput, onProgress?: (progress: ModelProgress) => void) => Promise<string>;

export type ImagineInput = {
  prompt: string;
  signal?: AbortSignal;
};

/** Ask for one still. The result is base64 image bytes, without a data-URL prefix. */
export type ImagineImage = (input: ImagineInput) => Promise<string>;

const ENDPOINT = "https://api.x.ai/v1/chat/completions";
const IMAGE_ENDPOINT = "https://api.x.ai/v1/images/generations";
const IMAGE_MODEL = "grok-imagine-image-2.0";

type ChatDelta = {
  content?: unknown;
  reasoning_content?: unknown;
  reasoning?: unknown;
};

type ChatChunk = {
  id?: unknown;
  model?: unknown;
  error?: { type?: unknown; code?: unknown };
  choices?: { finish_reason?: unknown; delta?: ChatDelta; message?: ChatDelta }[];
  usage?: {
    prompt_tokens?: unknown;
    completion_tokens?: unknown;
    input_tokens?: unknown;
    output_tokens?: unknown;
    completion_tokens_details?: { reasoning_tokens?: unknown };
  };
};

/**
 * How long a scaffold chat may go without a byte. A chunk, or the response headers, starts the window over.
 * There is no total limit. Undici's own headers timeout is 300s and its body timeout is the gap between chunks.
 * These limits use the same window so a quiet stretch is not cut off at 300s.
 */
export const CHAT_TIMEOUT_MS = 10 * 60 * 1000;

/** How often a live scaffold logs its phase and counts. */
export const STREAM_LOG_MS = 15_000;

/**
 * Undici limits for one scaffold chat.
 * `headersTimeout` is the wait for the first headers. `bodyTimeout` resets on each body chunk.
 * Both match the idle window so the 300s default is not the one that fires.
 */
export function chatLimits(timeoutMs: number): { headersTimeout: number; bodyTimeout: number; connectTimeout: number } {
  return { headersTimeout: timeoutMs, bodyTimeout: timeoutMs, connectTimeout: 30_000 };
}

/** Aborts after `timeoutMs` with no call to `touch`. Each `touch` starts that window over. */
export function idleTimeout(timeoutMs: number): { signal: AbortSignal; touch: () => void; close: () => void } {
  const controller = new AbortController();
  let timer: ReturnType<typeof setTimeout> | undefined;
  const arm = () => {
    if (timer !== undefined) clearTimeout(timer);
    timer = setTimeout(() => {
      controller.abort(new DOMException("The operation was aborted due to timeout", "TimeoutError"));
    }, timeoutMs);
  };
  arm();
  return {
    signal: controller.signal,
    touch() {
      if (controller.signal.aborted) return;
      arm();
    },
    close() {
      if (timer !== undefined) clearTimeout(timer);
      timer = undefined;
    },
  };
}

/** Resolves with `work`, or rejects with the abort reason once `signal` aborts. */
function untilAbort<T>(work: Promise<T>, signal: AbortSignal): Promise<T> {
  if (signal.aborted) return Promise.reject(signal.reason);
  return new Promise((resolve, reject) => {
    const onAbort = () => reject(signal.reason);
    signal.addEventListener("abort", onAbort, { once: true });
    work.then(
      (value) => {
        signal.removeEventListener("abort", onAbort);
        resolve(value);
      },
      (error: unknown) => {
        signal.removeEventListener("abort", onAbort);
        reject(error);
      },
    );
  });
}

/** The chat model. `XAI_MODEL` overrides the default. */
export function xaiModel(options: {
  apiKey: string;
  model?: string;
  fetch?: typeof fetch;
  timeoutMs?: number;
  logIntervalMs?: number;
}): ModelComplete {
  const model = options.model ?? "grok-4.7";
  const timeoutMs = options.timeoutMs ?? CHAT_TIMEOUT_MS;
  return async ({ system, user, signal }, onProgress) =>
    observeChat(model, system.length + user.length, async (span) => {
      recordChatInput(span, system, user);
      span.setAttribute("gen_ai.request.stream", true);
      const started = performance.now();
      const live: StreamLive = { phase: "headers", chunks: 0, reasoningCharacters: 0, contentCharacters: 0 };
      const agent = options.fetch ? undefined : new Agent(chatLimits(timeoutMs));
      const fetchImpl = options.fetch ?? ((url: string | URL | Request, init?: RequestInit) =>
        undiciFetch(url as string, { ...(init as UndiciRequestInit | undefined), dispatcher: agent }));
      const pulse = setInterval(() => recordStreamProgress(span, model, live), options.logIntervalMs ?? STREAM_LOG_MS);
      pulse.unref?.();
      const idle = idleTimeout(timeoutMs);
      try {
        const signals = [idle.signal];
        if (signal) signals.push(signal);
        let response: Response;
        try {
          response = await fetchImpl(ENDPOINT, {
            method: "POST",
            headers: {
              authorization: `Bearer ${options.apiKey}`,
              "content-type": "application/json",
            },
            body: JSON.stringify({
              model,
              stream: true,
              stream_options: { include_usage: true },
              messages: [
                { role: "system", content: system },
                { role: "user", content: user },
              ],
            }),
            signal: AbortSignal.any(signals),
          });
        } catch (error) {
          const failure = failureOf(error);
          noteChatError(span, failure.type);
          throw new Error(failure.message);
        }
        idle.touch();
        live.headersMs = Math.round(performance.now() - started);
        live.phase = "connected";
        span.setAttribute("scaffold.stream.headers_ms", live.headersMs);
        recordStreamProgress(span, model, live);
        if (!response.ok) {
          await response.body?.cancel().catch(() => undefined);
          noteChatError(span, `HTTP ${response.status}`);
          span.setAttribute("http.response.status_code", response.status);
          span.setStatus({ code: SpanStatusCode.ERROR, message: `HTTP ${response.status}` });
          throw new Error(`The model request failed (${response.status}).`);
        }
        onProgress?.({ phase: "connected" });
        const read = await readChatBody(response, span, live, started, idle.signal, idle.touch, onProgress);
        const content = read.content;
        recordChatUsage(span, {
          model,
          status: response.status,
          responseModel: read.responseModel,
          responseId: read.responseId,
          finishReason: read.finishReason,
          outputCharacters: content.length,
          inputTokens: tokenCount(read.usage?.prompt_tokens, read.usage?.input_tokens),
          outputTokens: tokenCount(read.usage?.completion_tokens, read.usage?.output_tokens),
          reasoningTokens: tokenCount(read.usage?.completion_tokens_details?.reasoning_tokens),
        });
        if (content.trim() === "") {
          noteChatError(span, read.finishReason === "length" ? "Length" : "EmptyContent");
          throw new Error(
            read.finishReason === "length"
              ? "The model stopped before the scaffold was finished."
              : "The model did not return a scaffold.",
          );
        }
        return content;
      } finally {
        idle.close();
        clearInterval(pulse);
        recordStreamProgress(span, model, live);
        await agent?.close().catch(() => undefined);
      }
    });
}

/**
 * One square 1k medium still from a prompt.
 * The bytes come back as base64 because a hosted URL expires.
 */
export function xaiImagine(options: {
  apiKey: string;
  fetch?: typeof fetch;
  timeoutMs?: number;
}): ImagineImage {
  const timeoutMs = options.timeoutMs ?? CHAT_TIMEOUT_MS;
  return ({ prompt, signal }) =>
    withSpan(
      `image ${IMAGE_MODEL}`,
      {
        "gen_ai.operation.name": "image",
        "gen_ai.provider.name": "xai",
        "gen_ai.request.model": IMAGE_MODEL,
        "server.address": "api.x.ai",
        "server.port": 443,
      },
      async (span) => {
        span.setAttribute("gen_ai.input.messages", JSON.stringify([{ role: "user", content: prompt }]));
        const agent = options.fetch ? undefined : new Agent(chatLimits(timeoutMs));
        const fetchImpl =
          options.fetch ??
          ((url: string | URL | Request, init?: RequestInit) =>
            undiciFetch(url as string, { ...(init as UndiciRequestInit | undefined), dispatcher: agent }));
        const idle = idleTimeout(timeoutMs);
        try {
          const signals = [idle.signal];
          if (signal) signals.push(signal);
          let response: Response;
          try {
            response = await fetchImpl(IMAGE_ENDPOINT, {
              method: "POST",
              headers: {
                authorization: `Bearer ${options.apiKey}`,
                "content-type": "application/json",
              },
              body: JSON.stringify({
                model: IMAGE_MODEL,
                prompt,
                aspect_ratio: "1:1",
                resolution: "1k",
                quality: "medium",
                response_format: "b64_json",
                n: 1,
              }),
              signal: AbortSignal.any(signals),
            });
          } catch (error) {
            if (isAbort(error)) throw error;
            if (timedOut(error)) throw new Error("The model took too long.");
            throw new Error("The picture request failed.");
          }
          idle.touch();
          span.setAttribute("http.response.status_code", response.status);
          if (!response.ok) {
            await response.body?.cancel().catch(() => undefined);
            throw new Error(`The picture request failed (${response.status}).`);
          }
          let payload: { data?: { b64_json?: unknown }[] };
          try {
            payload = (await response.json()) as { data?: { b64_json?: unknown }[] };
          } catch {
            throw new Error("The picture request failed.");
          }
          const encoded = payload.data?.[0]?.b64_json;
          if (typeof encoded !== "string" || encoded.trim() === "") throw new Error("The picture request failed.");
          const picture = encoded.trim();
          span.setAttribute("gen_ai.usage.output_characters", picture.length);
          return picture;
        } finally {
          idle.close();
          await agent?.close().catch(() => undefined);
        }
      },
      SpanKind.CLIENT,
    );
}

type ChatRead = {
  content: string;
  responseModel?: string;
  responseId?: string;
  finishReason?: string;
  usage?: ChatChunk["usage"];
};

async function readChatBody(
  response: Response,
  span: Span,
  live: StreamLive,
  started: number,
  signal: AbortSignal,
  touch: () => void,
  onProgress?: (progress: ModelProgress) => void,
): Promise<ChatRead> {
  const read: ChatRead = { content: "" };
  try {
    const type = response.headers.get("content-type") ?? "";
    if (type.includes("application/json")) {
      let payload: ChatChunk;
      try {
        payload = await untilAbort(response.json() as Promise<ChatChunk>, signal);
        touch();
      } catch (error) {
        const failure = failureOf(error);
        noteChatError(span, failure.type);
        throw new Error(failure.message);
      }
      return applyChunk(payload, span, live, started, onProgress, read);
    }
    const reader = response.body?.getReader();
    if (!reader) {
      noteChatError(span, "EmptyBody");
      throw new Error("The model request failed.");
    }
    const decoder = new TextDecoder();
    let buffer = "";
    const take = (data: string) => {
      if (data === "[DONE]") return;
      let payload: ChatChunk;
      try {
        payload = JSON.parse(data) as ChatChunk;
      } catch {
        noteChatError(span, "BadChunk");
        throw new Error("The model request failed.");
      }
      applyChunk(payload, span, live, started, onProgress, read);
    };
    try {
      while (true) {
        const next = await untilAbort(reader.read(), signal);
        if (next.done) break;
        touch();
        buffer += decoder.decode(next.value, { stream: true });
        buffer = takeSse(buffer, take);
      }
      buffer += decoder.decode();
      if (buffer.trim() !== "") takeSse(`${buffer}\n\n`, take);
    } catch (error) {
      await reader.cancel().catch(() => undefined);
      if (error instanceof Error && error.message === "The model request failed.") throw error;
      const failure = failureOf(error);
      noteChatError(span, failure.type);
      throw new Error(failure.message);
    }
    return read;
  } finally {
    recordChatOutput(span, read.content);
  }
}

function applyChunk(
  payload: ChatChunk,
  span: Span,
  live: StreamLive,
  started: number,
  onProgress: ((progress: ModelProgress) => void) | undefined,
  read: ChatRead,
): ChatRead {
  if (payload.error) {
    const type = shortText(payload.error.type) ?? shortText(payload.error.code) ?? "UpstreamError";
    noteChatError(span, type);
    throw new Error("The model request failed.");
  }
  noteChunk(span, live, started);
  read.responseId ??= shortText(payload.id);
  read.responseModel ??= shortText(payload.model);
  if (payload.usage) read.usage = payload.usage;
  const choice = payload.choices?.[0];
  const reason = shortText(choice?.finish_reason);
  if (reason) read.finishReason = reason;
  const delta = choice?.delta ?? choice?.message;
  const reasoning = textOf(delta?.reasoning_content) || textOf(delta?.reasoning);
  const piece = textOf(delta?.content);
  if (reasoning) {
    live.phase = "thinking";
    live.reasoningCharacters += reasoning.length;
    onProgress?.({ phase: "thinking", thinking: reasoning });
  }
  if (piece) {
    read.content += piece;
    live.phase = "writing";
    live.contentCharacters = read.content.length;
    onProgress?.({ phase: "writing", written: read.content.length });
  }
  return read;
}

function noteChunk(span: Span, live: StreamLive, started: number): void {
  live.chunks += 1;
  if (live.firstChunkMs !== undefined) return;
  live.firstChunkMs = Math.round(performance.now() - started);
  span.setAttribute("scaffold.stream.first_chunk_ms", live.firstChunkMs);
  span.addEvent("scaffold.stream.first_chunk", { "scaffold.stream.first_chunk_ms": live.firstChunkMs });
}

/** Split an SSE buffer on blank lines. A trailing CR stays in the rest so a split CRLF is not eaten. */
export function takeSse(buffer: string, onData: (data: string) => void): string {
  let text = buffer;
  let held = "";
  if (text.endsWith("\r")) {
    held = "\r";
    text = text.slice(0, -1);
  }
  text = text.replace(/\r\n/g, "\n");
  const parts = text.split("\n\n");
  const rest = (parts.pop() ?? "") + held;
  for (const part of parts) {
    const data = part
      .split("\n")
      .filter((line) => line.startsWith("data:"))
      .map((line) => line.slice(5).replace(/^ /, ""))
      .join("\n");
    if (data !== "") onData(data);
  }
  return rest;
}

function failureOf(error: unknown): { type: string; message: string } {
  const code = nestedCode(error);
  const name = nestedName(error);
  if (code === "UND_ERR_HEADERS_TIMEOUT" || name === "HeadersTimeoutError") {
    return { type: "HeadersTimeout", message: "The model sent no response before the connection gave up." };
  }
  if (code === "UND_ERR_BODY_TIMEOUT" || name === "BodyTimeoutError") {
    return { type: "BodyTimeout", message: "The model stopped sending updates." };
  }
  if (timedOut(error)) return { type: "TimeoutError", message: "The model took too long." };
  if (name === "AbortError") return { type: "AbortError", message: "The model request failed." };
  return { type: error instanceof Error ? error.name : "Error", message: "The model request failed." };
}

function isAbort(error: unknown): boolean {
  return error instanceof Error && (error.name === "AbortError" || isAbort((error as { cause?: unknown }).cause));
}

function timedOut(error: unknown): boolean {
  if (!(error instanceof Error)) return false;
  if (error.name === "TimeoutError") return true;
  const cause = (error as { cause?: unknown }).cause;
  return cause instanceof Error && (cause.name === "TimeoutError" || timedOut(cause));
}

function nestedCode(error: unknown): string | undefined {
  if (typeof error !== "object" || error === null) return undefined;
  const code = (error as { code?: unknown }).code;
  if (typeof code === "string") return code;
  return nestedCode((error as { cause?: unknown }).cause);
}

function nestedName(error: unknown): string | undefined {
  if (!(error instanceof Error)) return undefined;
  if (error.name === "TypeError" || error.name === "Error") {
    const cause = (error as { cause?: unknown }).cause;
    return nestedName(cause) ?? error.name;
  }
  return error.name;
}

function tokenCount(...values: unknown[]): number | undefined {
  for (const value of values) {
    if (typeof value === "number" && Number.isFinite(value)) return value;
  }
  return undefined;
}

function textOf(value: unknown): string {
  return typeof value === "string" ? value : "";
}

function shortText(value: unknown): string | undefined {
  if (typeof value !== "string") return undefined;
  const trimmed = value.trim();
  if (trimmed === "" || trimmed.length > 200) return undefined;
  return trimmed;
}
