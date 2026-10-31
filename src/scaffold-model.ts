import { SpanStatusCode } from "@opentelemetry/api";
import { noteChatError, observeChat, recordChatUsage } from "./telemetry";

export type ModelInput = {
  system: string;
  user: string;
};

export type ModelComplete = (input: ModelInput) => Promise<string>;

const ENDPOINT = "https://api.x.ai/v1/chat/completions";

type ChatPayload = {
  id?: unknown;
  model?: unknown;
  choices?: { finish_reason?: unknown; message?: { content?: unknown } }[];
  usage?: {
    prompt_tokens?: unknown;
    completion_tokens?: unknown;
    input_tokens?: unknown;
    output_tokens?: unknown;
    completion_tokens_details?: { reasoning_tokens?: unknown };
  };
};

/** A grok-4.7 scaffold of a full page, including the picture, outlasts a one-minute abort. */
export const CHAT_TIMEOUT_MS = 10 * 60 * 1000;

/** The chat model. `XAI_MODEL` overrides the default. */
export function xaiModel(options: {
  apiKey: string;
  model?: string;
  fetch?: typeof fetch;
  timeoutMs?: number;
}): ModelComplete {
  const fetchImpl = options.fetch ?? fetch;
  const model = options.model ?? "grok-4.7";
  return async ({ system, user }) =>
    observeChat(model, system.length + user.length, async (span) => {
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
            messages: [
              { role: "system", content: system },
              { role: "user", content: user },
            ],
          }),
          signal: AbortSignal.timeout(options.timeoutMs ?? CHAT_TIMEOUT_MS),
        });
      } catch (error) {
        noteChatError(span, error instanceof Error ? error.name : "Error");
        if (timedOut(error)) throw new Error("The model took too long.");
        throw new Error("The model request failed.");
      }
      if (!response.ok) {
        noteChatError(span, `HTTP ${response.status}`);
        span.setAttribute("http.response.status_code", response.status);
        span.setStatus({ code: SpanStatusCode.ERROR, message: `HTTP ${response.status}` });
        throw new Error(`The model request failed (${response.status}).`);
      }
      let payload: ChatPayload;
      try {
        payload = (await response.json()) as ChatPayload;
      } catch (error) {
        noteChatError(span, error instanceof Error ? error.name : "Error");
        throw new Error("The model request failed.");
      }
      const content = payload.choices?.[0]?.message?.content;
      recordChatUsage(span, {
        model,
        status: response.status,
        responseModel: shortText(payload.model),
        responseId: shortText(payload.id),
        finishReason: shortText(payload.choices?.[0]?.finish_reason),
        outputCharacters: typeof content === "string" ? content.length : 0,
        inputTokens: tokenCount(payload.usage?.prompt_tokens, payload.usage?.input_tokens),
        outputTokens: tokenCount(payload.usage?.completion_tokens, payload.usage?.output_tokens),
        reasoningTokens: tokenCount(payload.usage?.completion_tokens_details?.reasoning_tokens),
      });
      if (typeof content !== "string" || content.trim() === "") {
        noteChatError(span, "EmptyContent");
        throw new Error("The model did not return a scaffold.");
      }
      return content;
    });
}

function timedOut(error: unknown): boolean {
  if (!(error instanceof Error)) return false;
  if (error.name === "TimeoutError") return true;
  const cause = (error as { cause?: unknown }).cause;
  return cause instanceof Error && cause.name === "TimeoutError";
}

function tokenCount(...values: unknown[]): number | undefined {
  for (const value of values) {
    if (typeof value === "number" && Number.isFinite(value)) return value;
  }
  return undefined;
}

function shortText(value: unknown): string | undefined {
  if (typeof value !== "string") return undefined;
  const trimmed = value.trim();
  if (trimmed === "" || trimmed.length > 200) return undefined;
  return trimmed;
}
