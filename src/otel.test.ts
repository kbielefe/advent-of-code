import { afterEach, describe, expect, test } from "vitest";
import { incomingSpanName, resolveTelemetryEnv, type TelemetryTarget } from "./otel";
import { spanName } from "./telemetry";

const KEYS = [
  "OTEL_SDK_DISABLED",
  "OTEL_SERVICE_NAME",
  "OTEL_EXPORTER_OTLP_ENDPOINT",
  "OTEL_EXPORTER_OTLP_PROTOCOL",
  "OTEL_TRACES_SAMPLER",
] as const;

describe("telemetry endpoint", () => {
  const saved = new Map<string, string | undefined>();

  afterEach(() => {
    for (const key of KEYS) {
      const value = saved.get(key);
      if (value === undefined) delete process.env[key];
      else process.env[key] = value;
    }
    saved.clear();
  });

  test("targets the local Alloy HTTP receiver when nothing is set", () => {
    remember();
    for (const key of KEYS) delete process.env[key];
    expect(resolveTelemetryEnv()).toEqual({
      serviceName: "workshop",
      endpoint: "http://127.0.0.1:4318",
      protocol: "http/protobuf",
    } satisfies TelemetryTarget);
    expect(process.env.OTEL_TRACES_SAMPLER).toBe("parentbased_always_on");
  });

  test("keeps an explicit endpoint and stays off when the SDK is disabled", () => {
    remember();
    process.env.OTEL_EXPORTER_OTLP_ENDPOINT = "http://127.0.0.1:4318";
    process.env.OTEL_EXPORTER_OTLP_PROTOCOL = "http/protobuf";
    process.env.OTEL_SERVICE_NAME = "workshop";
    expect(resolveTelemetryEnv()?.endpoint).toBe("http://127.0.0.1:4318");
    process.env.OTEL_SDK_DISABLED = "true";
    expect(resolveTelemetryEnv()).toBeUndefined();
  });

  test("names the root span with the project and the path", () => {
    expect(spanName("scaffold.accept")).toBe("workshop scaffold.accept");
    expect(spanName("workshop scaffold")).toBe("workshop scaffold");
    expect(incomingSpanName("POST", "/api/scaffold?year=2025&day=1")).toBe("workshop POST /api/scaffold");
    expect(incomingSpanName(undefined, undefined)).toBe("workshop GET /");
  });

  test("does not invent an endpoint for an unsupported protocol", () => {
    remember();
    for (const key of KEYS) delete process.env[key];
    process.env.OTEL_EXPORTER_OTLP_PROTOCOL = "websocket";
    expect(resolveTelemetryEnv()).toBeUndefined();
    expect(process.env.OTEL_EXPORTER_OTLP_ENDPOINT).toBeUndefined();
  });

  function remember(): void {
    for (const key of KEYS) saved.set(key, process.env[key]);
  }
});
