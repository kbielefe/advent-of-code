import { metrics, trace, logs, SpanKind, SpanStatusCode, type Attributes, type Span } from "@opentelemetry/api";
import { SeverityNumber } from "@opentelemetry/api";

export const SERVICE = "workshop";

/** Prefix an operation. Traces share one MLflow experiment, and this service name stays on the resource. */
export function spanName(operation: string): string {
  const prefix = `${SERVICE} `;
  return operation.startsWith(prefix) ? operation : `${prefix}${operation}`;
}

const chatErrors = new WeakMap<Span, string>();

/** Trace a unit of work. A missing SDK records nothing and still runs the function. */
export async function withSpan<T>(
  name: string,
  attributes: Attributes,
  fn: (span: Span) => Promise<T>,
  kind: SpanKind = SpanKind.INTERNAL,
): Promise<T> {
  return trace.getTracer(SERVICE).startActiveSpan(spanName(name), { kind, attributes }, async (span) => {
    try {
      return await fn(span);
    } catch (error) {
      const message = error instanceof Error ? error.message : "The request failed.";
      span.recordException(error instanceof Error ? error : new Error(message));
      span.setStatus({ code: SpanStatusCode.ERROR, message });
      throw error;
    } finally {
      span.end();
    }
  });
}

/**
 * Trace one scaffold chat call.
 * The span records model, status, sizes, token counts, and the prompt and response.
 * It does not record the key. The progress log stays counts and phase.
 */
export async function observeChat<T>(model: string, inputCharacters: number, fn: (span: Span) => Promise<T>): Promise<T> {
  const labels: Attributes = {
    "gen_ai.operation.name": "chat",
    "gen_ai.provider.name": "xai",
    "gen_ai.request.model": model,
    "server.address": "api.x.ai",
    "server.port": 443,
    "gen_ai.usage.input_characters": inputCharacters,
  };
  const started = performance.now();
  return trace.getTracer(SERVICE).startActiveSpan(spanName(`chat ${model}`), { kind: SpanKind.CLIENT, attributes: labels }, async (span) => {
    let failed = false;
    try {
      return await fn(span);
    } catch (error) {
      failed = true;
      const message = error instanceof Error ? error.message : "The model request failed.";
      if (!chatErrors.has(span)) chatErrors.set(span, error instanceof Error ? error.name : "Error");
      span.recordException(error instanceof Error ? error : new Error(message));
      span.setStatus({ code: SpanStatusCode.ERROR, message });
      throw error;
    } finally {
      const elapsed = (performance.now() - started) / 1000;
      const errorType = chatErrors.get(span);
      const recorded: Attributes = errorType ? { ...labels, "error.type": errorType } : labels;
      const meter = metrics.getMeter(SERVICE);
      meter.createHistogram("gen_ai.client.operation.duration", {
        unit: "s",
        description: "Duration of scaffold chat requests",
        advice: { explicitBucketBoundaries: [0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10, 20, 40, 60, 120, 300, 600] },
      }).record(elapsed, recorded);
      meter.createCounter("gen_ai.client.operation.count", {
        unit: "{request}",
        description: "Scaffold chat requests",
      }).add(1, recorded);
      logs.getLogger(SERVICE).emit({
        severityNumber: failed ? SeverityNumber.WARN : SeverityNumber.INFO,
        severityText: failed ? "WARN" : "INFO",
        body: `chat ${model} ${elapsed.toFixed(3)}s`,
        attributes: recorded,
      });
      span.end();
    }
  });
}

/** Remember why a chat call failed. The type is a name such as `HeadersTimeout`, not a response body. */
export function noteChatError(span: Span, type: string): void {
  chatErrors.set(span, type);
  span.setAttribute("error.type", type);
}

export type StreamLive = {
  phase: "headers" | "connected" | "thinking" | "writing";
  chunks: number;
  reasoningCharacters: number;
  contentCharacters: number;
  headersMs?: number;
  firstChunkMs?: number;
};

/**
 * Record that a scaffold stream is still moving.
 * Counts and the phase only. The prompt, the response, and the thinking text stay off the log.
 */
export function recordStreamProgress(span: Span, model: string, live: StreamLive): void {
  const attributes: Attributes = {
    "gen_ai.operation.name": "chat",
    "gen_ai.provider.name": "xai",
    "gen_ai.request.model": model,
    "scaffold.stream.phase": live.phase,
    "scaffold.stream.chunks": live.chunks,
    "scaffold.stream.reasoning_characters": live.reasoningCharacters,
    "scaffold.stream.content_characters": live.contentCharacters,
  };
  if (live.headersMs !== undefined) attributes["scaffold.stream.headers_ms"] = live.headersMs;
  span.setAttribute("scaffold.stream.phase", live.phase);
  span.setAttribute("scaffold.stream.chunks", live.chunks);
  span.setAttribute("scaffold.stream.reasoning_characters", live.reasoningCharacters);
  span.setAttribute("scaffold.stream.content_characters", live.contentCharacters);
  span.addEvent("scaffold.stream.progress", attributes);
  logs.getLogger(SERVICE).emit({
    severityNumber: SeverityNumber.INFO,
    severityText: "INFO",
    body: `chat ${model} ${live.phase} ${live.chunks} chunks`,
    attributes,
  });
}

export type ChatUsage = {
  model: string;
  status: number;
  responseModel?: string;
  responseId?: string;
  finishReason?: string;
  outputCharacters?: number;
  inputTokens?: number;
  outputTokens?: number;
  reasoningTokens?: number;
};

/** Attach usage from a chat response. Token counts only. The prompt and response are separate attributes. */
export function recordChatUsage(span: Span, usage: ChatUsage): void {
  span.setAttribute("http.response.status_code", usage.status);
  if (usage.responseModel) span.setAttribute("gen_ai.response.model", usage.responseModel);
  if (usage.responseId) span.setAttribute("gen_ai.response.id", usage.responseId);
  if (usage.finishReason) span.setAttribute("gen_ai.response.finish_reasons", [usage.finishReason]);
  if (usage.outputCharacters !== undefined) span.setAttribute("gen_ai.usage.output_characters", usage.outputCharacters);
  const labels: Attributes = {
    "gen_ai.operation.name": "chat",
    "gen_ai.provider.name": "xai",
    "gen_ai.request.model": usage.model,
  };
  const histogram = metrics.getMeter(SERVICE).createHistogram("gen_ai.client.token.usage", {
    unit: "{token}",
    description: "Tokens reported for a scaffold chat request",
    advice: { explicitBucketBoundaries: [1, 50, 100, 250, 500, 1000, 2000, 4000, 8000, 16000, 32000] },
  });
  if (usage.inputTokens !== undefined) {
    span.setAttribute("gen_ai.usage.input_tokens", usage.inputTokens);
    histogram.record(usage.inputTokens, { ...labels, "gen_ai.token.type": "input" });
  }
  if (usage.outputTokens !== undefined) {
    span.setAttribute("gen_ai.usage.output_tokens", usage.outputTokens);
    histogram.record(usage.outputTokens, { ...labels, "gen_ai.token.type": "output" });
  }
  if (usage.reasoningTokens !== undefined) {
    span.setAttribute("gen_ai.usage.reasoning_tokens", usage.reasoningTokens);
    histogram.record(usage.reasoningTokens, { ...labels, "gen_ai.token.type": "reasoning" });
  }
}

/** The messages MLflow shows as the span input. The key is not one of them. */
export function recordChatInput(span: Span, system: string, user: string): void {
  span.setAttribute(
    "gen_ai.input.messages",
    JSON.stringify([
      { role: "system", content: system },
      { role: "user", content: user },
    ]),
  );
}

/** The assistant text MLflow shows as the span output. Thinking stays off this attribute. */
export function recordChatOutput(span: Span, content: string): void {
  span.setAttribute("gen_ai.output.messages", JSON.stringify([{ role: "assistant", content }]));
}
