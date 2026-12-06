import { ConsoleStdout, File, OpenFile, WASI } from "@bjorn3/browser_wasi_shim";

/** Run a WASI command once. stdout is the answer text. */
export async function runStdin(bytes, stdin) {
	const stdout = [];
	const stderr = [];
	const wasi = new WASI(
		["bench"],
		[],
		[
			new OpenFile(new File(new TextEncoder().encode(stdin))),
			new ConsoleStdout((data) => stdout.push(data)),
			new ConsoleStdout((data) => stderr.push(data)),
		],
		{ debug: false },
	);
	const { instance } = await WebAssembly.instantiate(bytes, {
		wasi_snapshot_preview1: wasi.wasiImport,
	});
	let code = 1;
	let trapped = "";
	// Loading the module is not part of the run.
	const started = performance.now();
	try {
		code = wasi.start(instance);
	} catch (error) {
		trapped = error instanceof Error ? error.message : "The wasm module trapped.";
	}
	const ms = performance.now() - started;
	return {
		ok: code === 0 && trapped === "",
		stdout: new TextDecoder().decode(concat(stdout)),
		stderr: trapped || new TextDecoder().decode(concat(stderr)),
		ms,
	};
}

function concat(parts) {
	const size = parts.reduce((sum, part) => sum + part.length, 0);
	const bytes = new Uint8Array(size);
	let offset = 0;
	for (const part of parts) {
		bytes.set(part, offset);
		offset += part.length;
	}
	return bytes;
}
