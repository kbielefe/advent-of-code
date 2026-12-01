/**
 * @param {unknown} name
 * @returns {{ ok: true, name: string } | { ok: false, message: string }}
 */
export function scratchName(name) {
	if (typeof name !== "string") return { ok: false, message: "A scratch input needs a name." };
	const trimmed = name.trim();
	if (trimmed.length === 0 || trimmed.length > 40 || /[\n\r\0]/.test(trimmed)) {
		return { ok: false, message: "A scratch input needs a name." };
	}
	return { ok: true, name: trimmed };
}

/** UTF-8 size. TextEncoder exists in the browser and in vitest. */
function utf8ByteLength(text) {
	return new TextEncoder().encode(text).length;
}

/**
 * @param {unknown} body
 * @returns {{ ok: true, body: string } | { ok: false, message: string }}
 */
export function scratchBody(body) {
	if (typeof body !== "string" || utf8ByteLength(body) > 1_000_000) {
		return { ok: false, message: "That scratch input was refused." };
	}
	return { ok: true, body };
}

/**
 * @template {object} T
 * @param {T} sample
 * @param {{ name: string, body: string }[]} scratches
 * @returns {T & { examples: { name: string, input: string }[], scratches: { name: string, input: string }[] }}
 */
export function withScratchExamples(sample, scratches) {
	const examples = Array.isArray(sample.examples) ? sample.examples : [];
	const added = scratches.map((scratch) => ({ name: scratch.name, input: scratch.body }));
	const next = examples.slice();
	for (const scratch of added) {
		const already = next.some((example) => example.name === scratch.name && example.input === scratch.input);
		if (!already) next.push(scratch);
	}
	return { ...sample, examples: next, scratches: added };
}

/**
 * @param {Document} doc
 * @param {{ scratches: { name: string, body: string }[], selected: string | null, draft: string, running: boolean, answer: string | null, error: string }} spec
 */
export function scratchPane(doc, spec) {
	const section = doc.createElement("section");
	section.className = "scratch-inputs";

	const heading = doc.createElement("h2");
	heading.textContent = "Scratch inputs";
	section.append(heading);

	for (const scratch of spec.scratches) {
		const pick = doc.createElement("button");
		pick.type = "button";
		pick.className = "scratch-pick";
		pick.setAttribute("data-scratch-pick", scratch.name);
		pick.textContent = scratch.name;
		if (scratch.name === spec.selected) pick.setAttribute("aria-current", "true");
		section.append(pick);
	}

	if (spec.selected !== null) {
		const selected = doc.createElement("p");
		selected.className = "scratch-selected";
		selected.textContent = spec.selected;
		section.append(selected);
	}

	const draft = doc.createElement("textarea");
	draft.id = "scratch-body";
	draft.setAttribute("aria-label", "Scratch input");
	draft.textContent = spec.draft;
	draft.value = spec.draft;
	setDisabled(draft, spec.running);
	section.append(draft);

	const name = doc.createElement("input");
	name.id = "scratch-name";
	name.type = "text";
	name.setAttribute("aria-label", "Scratch name");
	name.setAttribute("autocomplete", "off");
	name.maxLength = 40;
	name.setAttribute("maxlength", "40");
	name.value = typeof spec.name === "string" ? spec.name : "";
	setDisabled(name, spec.running);
	section.append(name);

	const add = button(doc, "scratch-add", "Add");
	const save = button(doc, "scratch-save", "Save");
	const remove = button(doc, "scratch-remove", "Remove");
	setDisabled(add, spec.running);
	setDisabled(save, spec.running || spec.selected === null);
	setDisabled(remove, spec.running || spec.selected === null);
	section.append(add, save, remove);

	if (typeof spec.answer === "string") {
		const answer = doc.createElement("p");
		answer.id = "scratch-answer";
		answer.textContent = spec.answer;
		section.append(answer);
	}
	if (spec.error !== "") {
		const error = doc.createElement("p");
		error.className = "scratch-error";
		error.textContent = spec.error;
		section.append(error);
	}

	return section;
}

/**
 * @param {Document} doc
 * @param {string} id
 * @param {string} text
 */
function button(doc, id, text) {
	const element = doc.createElement("button");
	element.id = id;
	element.type = "button";
	element.textContent = text;
	return element;
}

/**
 * @param {HTMLElement} element
 * @param {boolean} disabled
 */
function setDisabled(element, disabled) {
	element.disabled = disabled;
	if (disabled) element.setAttribute("disabled", "");
	else element.removeAttribute("disabled");
}
