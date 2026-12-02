const KEYWORDS = new Set(
	"case class data default deriving do else foreign if import in infix infixl infixr instance let module newtype of then type where ccall export qualified hiding as".split(
		" ",
	),
);

/** Haskell color for the bench. Keywords, comments, strings, and undefined. No language server. */
export function highlightHaskell(source) {
	let html = "";
	let index = 0;
	while (index < source.length) {
		if (source.startsWith("{-", index)) {
			const end = closeComment(source, index + 2);
			html += span("comment", source.slice(index, end));
			index = end;
			continue;
		}
		if (source.startsWith("--", index)) {
			const newline = source.indexOf("\n", index);
			const end = newline === -1 ? source.length : newline;
			html += span("comment", source.slice(index, end));
			index = end;
			continue;
		}
		if (source[index] === '"') {
			const end = closeString(source, index);
			html += span("string", source.slice(index, end));
			index = end;
			continue;
		}
		if (source[index] === "'") {
			const end = closeChar(source, index);
			html += span("string", source.slice(index, end));
			index = end;
			continue;
		}
		const word = /^[A-Za-z_][A-Za-z0-9_']*/.exec(source.slice(index));
		if (word) {
			const text = word[0];
			const kind = text === "undefined" ? "hole" : KEYWORDS.has(text) ? "kw" : "";
			html += kind ? span(kind, text) : escapeHtml(text);
			index += text.length;
			continue;
		}
		html += escapeHtml(source[index]);
		index += 1;
	}
	return html;
}

function closeComment(source, index) {
	let depth = 1;
	let cursor = index;
	while (cursor < source.length && depth > 0) {
		if (source.startsWith("{-", cursor)) {
			depth += 1;
			cursor += 2;
			continue;
		}
		if (source.startsWith("-}", cursor)) {
			depth -= 1;
			cursor += 2;
			continue;
		}
		cursor += 1;
	}
	return cursor;
}

function closeString(source, index) {
	let cursor = index + 1;
	while (cursor < source.length) {
		if (source[cursor] === "\\") {
			cursor += 2;
			continue;
		}
		cursor += 1;
		if (source[cursor - 1] === '"') return cursor;
	}
	return source.length;
}

function closeChar(source, index) {
	let cursor = index + 1;
	if (source[cursor] === "\\") cursor += 2;
	else cursor += 1;
	if (source[cursor] === "'") return cursor + 1;
	return index + 1;
}

function span(kind, text) {
	return `<span class="${kind}">${escapeHtml(text)}</span>`;
}

function escapeHtml(text) {
	return text.replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");
}
