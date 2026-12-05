import { isFixtureExpression } from "./scaffold-accept";

/** Calls for functions a human added to Solve.hs. Part bindings stay out. */
const RESERVED = new Set(["part1", "part2", "parse", "answer"]);

export type Signature = { name: string; type: string };

export type HelperCall = { name: string; call: string };

export type TypeEnvironment = {
  aliases: Map<string, string>;
  values: Map<string, string>;
};

/** Top-level signatures, with an indented continuation joined onto one line. */
export function definedSignatures(source: string): Signature[] {
  const lines = source.split("\n");
  const found: Signature[] = [];
  for (let index = 0; index < lines.length; index += 1) {
    const match = /^([a-z][A-Za-z0-9_']*)\s*::\s*(.*)$/.exec(lines[index] ?? "");
    if (!match?.[1] || match[2] === undefined) continue;
    if (RESERVED.has(match[1])) continue;
    let type = match[2];
    while (index + 1 < lines.length && /^\s+\S/.test(lines[index + 1] ?? "")) {
      index += 1;
      type += ` ${lines[index]?.trim() ?? ""}`;
    }
    found.push({ name: match[1], type: type.replace(/\s+/g, " ").trim() });
  }
  return found;
}

/** Aliases and the simplest value of each data type declared in these modules. */
export function typeEnvironment(sources: string[]): TypeEnvironment {
  const aliases = new Map<string, string>();
  const values = new Map<string, string>();
  const env = { aliases, values };
  for (const source of sources) {
    for (const line of logicalLines(source)) {
      const alias = /^type\s+([A-Z][A-Za-z0-9_']*)\s*=\s*(.+)$/.exec(line);
      if (alias?.[1] && alias[2]) aliases.set(alias[1], alias[2].trim());
      const data = /^data\s+([A-Z][A-Za-z0-9_']*)(?:\s+[a-z][A-Za-z0-9_']*)*\s*=\s*(.+)$/.exec(line);
      if (data?.[1] && data[2]) {
        const value = firstConstructor(data[2], env);
        if (value) values.set(data[1], value);
      }
    }
  }
  return env;
}

/**
 * One or two calls whose arguments match the signature.
 * A second call changes the first integral argument from 0 to 1.
 * A signature with a free type variable, or an argument we cannot build, is skipped.
 */
export function callsForSignature(name: string, type: string, env: TypeEnvironment): HelperCall[] {
  const body = dropConstraints(type);
  if (!body) return [];
  const pieces = splitTop(body, "->");
  if (pieces.length === 0) return [];
  const args = pieces.slice(0, -1);
  if (pieces.some((piece) => hasTypeVariable(piece))) return [];
  const values = args.map((arg) => literal(arg.trim(), env));
  if (values.some((value) => value === null)) return [];
  const filled = values.map((value) => value ?? "");
  const first = apply(name, filled);
  const calls = [first];
  const sample = args.findIndex((arg, index) => filled[index] === "0" && /\b(Int|Integer|Word|Natural|Double|Float)\b/.test(arg));
  if (sample >= 0) {
    const next = [...filled];
    next[sample] = "1";
    calls.push(apply(name, next));
  }
  return calls.map((call) => ({ name: call, call }));
}

/** Calls for signatures that do not already have a stored call. */
export function helperCalls(solve: string, otherSources: string[], existingCalls: string[]): HelperCall[] {
  const env = typeEnvironment([solve, ...otherSources]);
  const taken = new Set(existingCalls);
  const covered = new Set(
    existingCalls.map((call) => /^([a-z][A-Za-z0-9_']*)\b/.exec(call)?.[1] ?? "").filter((name) => name !== ""),
  );
  const planned: HelperCall[] = [];
  for (const signature of definedSignatures(solve)) {
    if (covered.has(signature.name)) continue;
    for (const call of callsForSignature(signature.name, signature.type, env)) {
      if (!isFixtureExpression(call.call) || taken.has(call.call)) continue;
      taken.add(call.call);
      planned.push(call);
    }
  }
  return planned;
}

function apply(name: string, args: string[]): string {
  if (args.length === 0) return name;
  return `${name} ${args.map(parenthesize).join(" ")}`;
}

/** A constructor application has to stay one argument. */
function parenthesize(value: string): string {
  if (/^[A-Za-z0-9_']+$/.test(value) || /^["'(\[]/.test(value)) return value;
  return `(${value})`;
}

function logicalLines(source: string): string[] {
  const lines = source.split("\n");
  const joined: string[] = [];
  for (const line of lines) {
    if (/^\s+\S/.test(line) && joined.length > 0) {
      joined[joined.length - 1] = `${joined[joined.length - 1]} ${line.trim()}`;
    } else joined.push(line.trim());
  }
  return joined.filter((line) => line !== "");
}

function dropConstraints(type: string): string | null {
  let depth = 0;
  for (let index = 0; index < type.length - 1; index += 1) {
    const char = type[index];
    if (char === "(" || char === "[") depth += 1;
    else if (char === ")" || char === "]") depth -= 1;
    if (depth === 0 && type.startsWith("=>", index)) return type.slice(index + 2).trim();
  }
  return type.trim();
}

function hasTypeVariable(type: string): boolean {
  return /\b[a-z][A-Za-z0-9_']*\b/.test(type);
}

function literal(type: string, env: TypeEnvironment, seen = new Set<string>()): string | null {
  const bare = type.trim().replace(/\s+/g, " ");
  if (bare === "") return null;
  const alias = env.aliases.get(bare);
  if (alias) {
    if (seen.has(bare)) return null;
    seen.add(bare);
    return literal(alias, env, seen);
  }
  if (["Int", "Integer", "Word", "Natural", "Int64", "Double", "Float"].includes(bare)) return "0";
  if (bare === "Bool") return "False";
  if (bare === "Char") return "'a'";
  if (bare === "String" || bare === "Text" || bare === "[Char]") return '""';
  if (/^\[.+\]$/.test(bare)) return "[]";
  if (bare.startsWith("Maybe ") || bare === "Maybe") return "Nothing";
  const known = env.values.get(bare);
  if (known) return known;
  if (bare.startsWith("(") && bare.endsWith(")")) {
    const fields = splitTop(bare.slice(1, -1), ",");
    if (fields.length < 2) return null;
    const parts = fields.map((field) => literal(field, env, seen));
    if (parts.some((part) => part === null)) return null;
    return `(${parts.join(", ")})`;
  }
  return null;
}

function firstConstructor(rhs: string, env: TypeEnvironment): string | null {
  const body = rhs.replace(/\bderiving\b[\s\S]*$/, "").trim();
  for (const option of splitTop(body, "|")) {
    const tokens = option.trim().split(/\s+/).filter((token) => token !== "");
    const name = tokens[0];
    if (!name || !/^[A-Z]/.test(name)) continue;
    if (tokens.length === 1) return name;
    const args = tokens.slice(1).map((token) => literal(token, env));
    if (args.some((arg) => arg === null)) continue;
    return `${name} ${args.join(" ")}`;
  }
  return null;
}

function splitTop(type: string, separator: string): string[] {
  const parts: string[] = [];
  let depth = 0;
  let current = "";
  for (let index = 0; index < type.length; index += 1) {
    const char = type[index] ?? "";
    if (char === "(" || char === "[") depth += 1;
    else if (char === ")" || char === "]") depth = Math.max(0, depth - 1);
    if (depth === 0 && type.startsWith(separator, index)) {
      parts.push(current.trim());
      current = "";
      index += separator.length - 1;
      continue;
    }
    current += char;
  }
  if (current.trim() !== "") parts.push(current.trim());
  return parts;
}
