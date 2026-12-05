import { loadEnv } from "./env";
import { setupTelemetry } from "./otel";
import { createApp } from "./server";
import { fileURLToPath } from "node:url";
import { databaseFileName, openStore } from "./store";

loadEnv();
const telemetry = setupTelemetry();
const stop = (code: number) => {
  void Promise.resolve(telemetry?.shutdown()).finally(() => {
    process.exit(code);
  });
};
process.once("SIGINT", () => stop(130));
process.once("SIGTERM", () => stop(0));

const port = Number(process.env.PORT ?? 4173);
if (!Number.isInteger(port) || port < 1) throw new Error(`PORT must be a positive integer, got ${process.env.PORT}`);

const store = openStore(databaseFileName);
const server = createApp({
  store,
  now: clock(),
  daysRoot: fileURLToPath(new URL("../haskell/days/", import.meta.url)),
});
server.listen(port, "127.0.0.1", () => {
  console.log(`Workshop at http://127.0.0.1:${port}`);
});

function clock(): () => Date {
  const raw = process.env.AOC_NOW;
  if (!raw) return () => new Date();
  const parsed = Date.parse(raw);
  if (Number.isNaN(parsed)) throw new Error(`AOC_NOW is not a timestamp: ${raw}`);
  const offset = parsed - Date.now();
  return () => new Date(Date.now() + offset);
}
