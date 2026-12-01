import { scratchBody, scratchName } from "../public/scratch.js";
import type { Store } from "./store";

export type ScratchRow = { name: string; body: string };

export type ScratchResult = { ok: true; scratches: ScratchRow[] } | { ok: false; message: string };

/** Scratch rows only, in inputs() order. */
export function listScratches(store: Store, year: number, day: number): ScratchRow[] {
  const rows: ScratchRow[] = [];
  for (const input of store.inputs(year, day)) {
    if (input.kind !== "scratch" || input.name === null) continue;
    rows.push({ name: input.name, body: input.body });
  }
  return rows;
}

/** Validates, then stores a scratch input. The official row is not written. */
export function saveScratch(
  store: Store,
  request: { year: number; day: number; name: unknown; body: unknown },
): ScratchResult {
  const name = scratchName(request.name);
  if (!name.ok) return { ok: false, message: name.message };
  const body = scratchBody(request.body);
  if (!body.ok) return { ok: false, message: body.message };
  store.putScratchInput(request.year, request.day, name.name, body.body);
  return { ok: true, scratches: listScratches(store, request.year, request.day) };
}

/** Validates, then deletes one scratch input. An invalid name deletes nothing. */
export function removeScratch(
  store: Store,
  request: { year: number; day: number; name: unknown },
): ScratchResult {
  const name = scratchName(request.name);
  if (!name.ok) return { ok: false, message: name.message };
  store.deleteScratchInput(request.year, request.day, name.name);
  return { ok: true, scratches: listScratches(store, request.year, request.day) };
}
