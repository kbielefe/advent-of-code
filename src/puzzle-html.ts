/**
 * The day article from a stored adventofcode.com page.
 * Part 1 is the first `day-desc` article. Part 2 is the article with the part-two heading.
 * The site header, nav, and footer are left out. Scripts, images, and other fetches are removed.
 * Returns null when the page has no day-desc article, so the caller can show the stored text.
 */
export function partArticle(html: string, part: 1 | 2): string | null {
  const articles = dayArticles(html).map(sanitizeArticle).filter((article) => article !== "");
  if (articles.length === 0) return null;
  if (part === 1) return articles[0] ?? null;
  const marked = articles.find((article) => /\bid\s*=\s*["']part2["']/i.test(article));
  if (marked) return marked;
  return articles.length >= 2 ? (articles[1] ?? null) : null;
}

function dayArticles(html: string): string[] {
  const found: string[] = [];
  const opener = /<article\b[^>]*>/gi;
  let match: RegExpExecArray | null;
  while ((match = opener.exec(html))) {
    const open = match[0];
    if (!hasClass(open, "day-desc")) continue;
    const end = closeArticle(html, match.index + open.length);
    if (end < 0) continue;
    found.push(html.slice(match.index, end));
    opener.lastIndex = end;
  }
  return found;
}

function hasClass(openTag: string, name: string): boolean {
  const attr = /\bclass\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]+))/i.exec(openTag);
  const value = attr?.[1] ?? attr?.[2] ?? attr?.[3] ?? "";
  return value.split(/\s+/).includes(name);
}

/** Depth of `article` tags, starting just after the opener we already accepted. */
function closeArticle(html: string, from: number): number {
  const tags = /<\/?article\b[^>]*>/gi;
  tags.lastIndex = from;
  let depth = 1;
  let match: RegExpExecArray | null;
  while ((match = tags.exec(html))) {
    depth += match[0].startsWith("</") ? -1 : 1;
    if (depth === 0) return tags.lastIndex;
  }
  return -1;
}

const DROPPED = ["script", "style", "iframe", "object", "embed", "svg", "noscript", "form", "video", "audio"];

function sanitizeArticle(html: string): string {
  let out = html;
  for (const tag of DROPPED) {
    out = out.replace(new RegExp(`<${tag}\\b[^>]*>[\\s\\S]*?</${tag}>`, "gi"), "");
    out = out.replace(new RegExp(`<${tag}\\b[^>]*/?>`, "gi"), "");
  }
  out = out.replace(/<(?:img|link|meta|base|source|track|input|button)\b[^>]*\/?>/gi, "");
  out = out.replace(/\s+on[a-z]+\s*=\s*("[^"]*"|'[^']*'|[^\s>]+)/gi, "");
  out = out.replace(/\s+style\s*=\s*("[^"]*"|'[^']*'|[^\s>]+)/gi, "");
  out = out.replace(/\s+(?:href|src|srcset|action)\s*=\s*("[^"]*"|'[^']*'|[^\s>]+)/gi, "");
  return out.trim();
}
