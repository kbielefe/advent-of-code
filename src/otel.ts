import { HttpInstrumentation } from "@opentelemetry/instrumentation-http";
import { UndiciInstrumentation } from "@opentelemetry/instrumentation-undici";
import { NodeSDK } from "@opentelemetry/sdk-node";
import type { IncomingMessage } from "node:http";

const SERVICE = "workshop";
const HTTP_PROTOCOLS = new Set(["http/protobuf", "http"]);

export type TelemetryTarget = {
  serviceName: string;
  endpoint: string;
  protocol: string;
};

let started = false;
let shutdownFn: (() => Promise<void>) | undefined;

/**
 * Point unset OpenTelemetry settings at the local Alloy OTLP HTTP receiver.
 * `OTEL_SDK_DISABLED=true` leaves telemetry off. An explicit endpoint is kept.
 */
export function resolveTelemetryEnv(
  env: Record<string, string | undefined> = process.env,
): TelemetryTarget | undefined {
  if (env.OTEL_SDK_DISABLED === "true") return undefined;
  const protocol = (env.OTEL_EXPORTER_OTLP_PROTOCOL ?? "http/protobuf").trim() || "http/protobuf";
  if (!HTTP_PROTOCOLS.has(protocol) && protocol !== "grpc") return undefined;
  env.OTEL_SERVICE_NAME ??= SERVICE;
  env.OTEL_EXPORTER_OTLP_PROTOCOL ??= protocol;
  env.OTEL_TRACES_SAMPLER ??= "parentbased_always_on";
  if (protocol === "grpc") env.OTEL_EXPORTER_OTLP_ENDPOINT ??= "http://127.0.0.1:4317";
  else env.OTEL_EXPORTER_OTLP_ENDPOINT ??= "http://127.0.0.1:4318";
  const endpoint = env.OTEL_EXPORTER_OTLP_ENDPOINT.trim();
  if (endpoint === "") return undefined;
  return { serviceName: env.OTEL_SERVICE_NAME, endpoint, protocol };
}

/** Start OTLP export. Safe to call once. The day poll and static files are not traced. */
export function setupTelemetry(): { shutdown: () => Promise<void> } | undefined {
  if (started) return shutdownFn ? { shutdown: shutdownFn } : undefined;
  const target = resolveTelemetryEnv();
  if (!target) {
    console.log("OpenTelemetry off");
    return undefined;
  }
  const sdk = new NodeSDK({
    instrumentations: [
      new HttpInstrumentation({ ignoreIncomingRequestHook: ignoreIncoming }),
      new UndiciInstrumentation({ requireParentforSpans: true }),
    ],
  });
  sdk.start();
  started = true;
  shutdownFn = () => sdk.shutdown();
  console.log(`OpenTelemetry on (${target.serviceName} → ${target.endpoint})`);
  return { shutdown: shutdownFn };
}

/** Skip the one-second day poll and every static file. API calls other than that poll stay. */
function ignoreIncoming(request: IncomingMessage): boolean {
  const path = (request.url ?? "/").split("?")[0] ?? "/";
  if (request.method === "GET" && path === "/api/day") return true;
  return !path.startsWith("/api/");
}
