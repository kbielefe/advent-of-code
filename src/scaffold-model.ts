export type ModelInput = {
  system: string;
  user: string;
};

export type ModelComplete = (input: ModelInput) => Promise<string>;

const ENDPOINT = "https://api.x.ai/v1/chat/completions";

/** The chat model. `XAI_MODEL` overrides the default. */
export function xaiModel(options: {
  apiKey: string;
  model?: string;
  fetch?: typeof fetch;
}): ModelComplete {
  const fetchImpl = options.fetch ?? fetch;
  const model = options.model ?? "grok-4.7";
  return async ({ system, user }) => {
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
        signal: AbortSignal.timeout(60_000),
      });
    } catch {
      throw new Error("The model request failed.");
    }
    if (!response.ok) throw new Error(`The model request failed (${response.status}).`);
    const payload = (await response.json()) as { choices?: { message?: { content?: unknown } }[] };
    const content = payload.choices?.[0]?.message?.content;
    if (typeof content !== "string" || content.trim() === "") {
      throw new Error("The model did not return a scaffold.");
    }
    return content;
  };
}
