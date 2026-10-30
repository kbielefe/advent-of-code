import { ConsoleStdout, File, OpenFile, WASI } from "@bjorn3/browser_wasi_shim";

/** Call the exported Haskell `answer` in a WASI reactor. */
export async function callAnswer(bytes) {
	const wasi = new WASI(
		[],
		[],
		[new OpenFile(new File([])), ConsoleStdout.lineBuffered(() => {}), ConsoleStdout.lineBuffered(() => {})],
		{ debug: false },
	);
	const { instance } = await WebAssembly.instantiate(bytes, {
		wasi_snapshot_preview1: wasi.wasiImport,
	});
	wasi.initialize(instance);
	const exported = instance.exports;
	exported.hs_init(0, 0);
	return exported.answer();
}

async function boot() {
	const result = document.getElementById("result");
	const notice = document.getElementById("notice");
	if (!result || !notice) return;
	try {
		const response = await fetch("/answer.wasm");
		if (!response.ok) throw new Error("Compile it with haskell/compile haskell/answer/Answer.hs");
		const value = await callAnswer(await response.arrayBuffer());
		result.textContent = String(value);
		notice.textContent = "";
	} catch (error) {
		result.textContent = "";
		notice.textContent = error instanceof Error ? error.message : "The wasm module did not run.";
	}
}

if (typeof document !== "undefined") void boot();
