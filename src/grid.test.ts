import { describe, expect, test } from "vitest";
import { mountGrid } from "../public/grid.js";
import { boot } from "../public/grid-demo.js";
import { renderSnow } from "../public/snow.js";

const frames = [
	{
		cells: [
			[".", "#"],
			[".", "."],
		],
		marker: { row: 0, col: 0 },
	},
	{
		cells: [
			[".", "#"],
			["A", "."],
		],
		marker: { row: 1, col: 0 },
	},
];

describe("grid scene", () => {
	test("draws the cells and the marker, and steps without playing when motion is reduced", () => {
		const doc = fakeDocument();
		const scheduled: number[] = [];
		const player = mountGrid(doc.grid, {
			document: doc,
			frames,
			reducedMotion: true,
			schedule(_fn: () => void, ms: number) {
				scheduled.push(ms);
				return scheduled.length;
			},
		});
		expect(player.playing).toBe(false);
		expect(player.index).toBe(0);
		expect(scheduled).toEqual([]);
		expect(texts(doc.grid)).toEqual([".", "#", ".", "."]);
		expect(marked(doc.grid)?.textContent).toBe(".");
		expect(marked(doc.grid)?.attributes["aria-current"]).toBe("true");
		expect(status(doc)).toBe("Frame 1 of 2");

		click(doc, "grid-next");
		expect(player.index).toBe(1);
		expect(texts(doc.grid)).toEqual([".", "#", "A", "."]);
		expect(marked(doc.grid)?.textContent).toBe("A");
		expect(status(doc)).toBe("Frame 2 of 2");
		expect(button(doc, "grid-next")?.disabled).toBe(true);
		expect(player.playing).toBe(false);
	});

	test("plays the sequence on a timer when motion is allowed", () => {
		const doc = fakeDocument();
		const queued: Array<() => void> = [];
		const player = mountGrid(doc.grid, {
			document: doc,
			frames,
			reducedMotion: false,
			intervalMs: 700,
			schedule(fn) {
				queued.push(fn);
				return queued.length;
			},
			cancel() {},
		});
		expect(player.playing).toBe(true);
		expect(button(doc, "grid-play")?.textContent).toBe("Pause");
		expect(queued).toHaveLength(1);
		queued.shift()?.();
		expect(player.index).toBe(1);
		expect(player.playing).toBe(false);
		expect(button(doc, "grid-play")?.textContent).toBe("Play");
	});

	test("refuses a sequence whose frames do not share a shape", () => {
		const doc = fakeDocument();
		expect(() => mountGrid(doc.grid, { document: doc, frames: [{ cells: [["."]] }, { cells: [[".", "."]] }] })).toThrow(
			/same shape/,
		);
		expect(() => mountGrid(doc.grid, { document: doc, frames: [] })).toThrow(/at least one frame/);
		expect(() =>
			mountGrid(doc.grid, { document: doc, frames: [{ cells: [["."]], marker: { row: 1, col: 0 } }] }),
		).toThrow(/not on a cell/);
	});

	test("the workshop page shows the hardcoded walk and does not autoplay when motion is reduced", () => {
		const doc = fakeDocument();
		const player = boot(doc, {
			matchMedia: () => ({ matches: true }),
			schedule() {
				throw new Error("reduced motion must not autoplay");
			},
		});
		expect(doc.snow.children).toEqual([]);
		expect(player?.playing).toBe(false);
		expect(player?.index).toBe(0);
		expect(marked(doc.grid)?.attributes["aria-rowindex"]).toBe("1");
		expect(texts(doc.grid).filter((text) => text === "#")).toHaveLength(5);
		click(doc, "grid-next");
		expect(player?.index).toBe(1);
		expect(marked(doc.grid)?.attributes["aria-colindex"]).toBe("2");
		expect(status(doc)).toBe("Frame 2 of 17");
	});

	test("the workshop page autoplays and lets the snow fall when motion is allowed", () => {
		const doc = fakeDocument();
		const queued: number[] = [];
		const player = boot(doc, {
			matchMedia: () => ({ matches: false }),
			schedule(_fn: () => void, ms: number) {
				queued.push(ms);
				return queued.length;
			},
			cancel() {},
		});
		expect(doc.snow.children).toHaveLength(30);
		expect(player?.playing).toBe(true);
		expect(queued).toEqual([700]);
	});

	test("snow stays off when motion is reduced", () => {
		const doc = fakeDocument();
		renderSnow(doc, () => ({ matches: true }));
		expect(doc.snow.children).toEqual([]);
		renderSnow(doc, () => ({ matches: false }));
		expect(doc.snow.children).toHaveLength(30);
	});
});

type Node = {
	id: string;
	tag: string;
	className: string;
	textContent: string;
	type: string;
	disabled: boolean;
	style: { cssText?: string; gridTemplateColumns?: string };
	attributes: Record<string, string>;
	children: Node[];
	listeners: Record<string, () => void>;
	append: (...nodes: Node[]) => void;
	replaceChildren: (...nodes: Node[]) => void;
	setAttribute: (name: string, value: string) => void;
	addEventListener: (type: string, fn: () => void) => void;
};

function fakeDocument() {
	const nodes = new Map<string, Node>();
	function make(tag = "div"): Node {
		const node: Node = {
			id: "",
			tag,
			className: "",
			textContent: "",
			type: "",
			disabled: false,
			style: {},
			attributes: {},
			children: [],
			listeners: {},
			append(...extra) {
				this.children.push(...extra);
			},
			replaceChildren(...extra) {
				this.children = [...extra];
			},
			setAttribute(name, value) {
				this.attributes[name] = value;
			},
			addEventListener(type, fn) {
				this.listeners[type] = fn;
			},
		};
		return node;
	}
	const snow = make("div");
	snow.id = "snow";
	const grid = make("div");
	grid.id = "grid";
	nodes.set("snow", snow);
	nodes.set("grid", grid);
	return {
		snow,
		grid,
		getElementById(id: string) {
			return nodes.get(id) ?? walk(grid).find((node) => node.id === id) ?? null;
		},
		createElement(tag?: string) {
			return make(tag);
		},
	};
}

function button(doc: ReturnType<typeof fakeDocument>, id: string): Node | undefined {
	return walk(doc.grid).find((node) => node.id === id);
}

function click(doc: ReturnType<typeof fakeDocument>, id: string) {
	button(doc, id)?.listeners.click?.();
}

function status(doc: ReturnType<typeof fakeDocument>): string | undefined {
	return walk(doc.grid).find((node) => node.id === "grid-status")?.textContent;
}

function texts(root: Node): string[] {
	return walk(root)
		.filter((node) => node.className.split(" ").includes("grid-cell"))
		.map((node) => node.textContent);
}

function marked(root: Node): Node | undefined {
	return walk(root).find((node) => node.className.split(" ").includes("is-marked"));
}

function walk(node: Node | null): Node[] {
	if (!node) return [];
	return [node, ...node.children.flatMap((child) => walk(child))];
}
