import { describe, expect, test } from "vitest";
import { puzzleText } from "./scaffold-accept";
import { partArticle } from "./puzzle-html";

const PAGE = `<!DOCTYPE html>
<html><head><title>site</title><link rel="stylesheet" href="https://adventofcode.com/static/style.css"></head>
<body>
<header>site header</header><nav>calendar</nav>
<main>
<article class="day-desc"><h2>--- Day 3: Widgets ---</h2>
<p>Count the <em>widgets</em>.</p>
<script>alert("no")</script>
<img src="https://adventofcode.com/favicon.png" alt="icon">
<p onclick="steal()">Keep this sentence.</p>
</article>
<article class="day-desc"><h2 id="part2">--- Part Two ---</h2>
<p>Then fold them.</p>
<img src="https://adventofcode.com/other.png">
</article>
</main>
<footer>site footer</footer>
</body></html>`;

describe("puzzle part html", () => {
  test("part 1 is the first day article, without the site or anything that fetches", () => {
    const article = partArticle(PAGE, 1);
    expect(article).toContain("Count the <em>widgets</em>.");
    expect(article).toContain("Keep this sentence.");
    expect(article).not.toContain("site header");
    expect(article).not.toContain("site footer");
    expect(article).not.toContain("calendar");
    expect(article).not.toContain("Part Two");
    expect(article).not.toContain("<script");
    expect(article).not.toContain("<img");
    expect(article).not.toContain("onclick");
    expect(article).not.toContain("adventofcode.com");
    expect(article?.startsWith("<article")).toBe(true);
  });

  test("part 2 is only the article with the part-two heading", () => {
    const article = partArticle(PAGE, 2);
    expect(article).toContain("Then fold them.");
    expect(article).toContain('id="part2"');
    expect(article).not.toContain("widgets");
    expect(article).not.toContain("<img");
    expect(article).not.toContain("site header");
  });

  test("a page with no day article stays untouched", () => {
    expect(partArticle("<article>part one</article>", 1)).toBeNull();
    expect(partArticle("stored page", 1)).toBeNull();
    expect(puzzleText("<article>part one</article>", "stored page")).toBe("<article>part one</article>\n\nstored page");
  });

  test("the scaffold user message is the extracted articles", () => {
    const part2 = PAGE;
    const part1 = PAGE.replace(/<article class="day-desc"><h2 id="part2">[\s\S]*<\/article>/, "");
    expect(puzzleText(part1, part2)).toBe(`${partArticle(part1, 1)}\n\n${partArticle(part2, 2)}`);
    expect(puzzleText(part1, part2)).not.toContain("site header");
    expect(puzzleText(part1, part2)).not.toContain("<script");
    expect(puzzleText(part1, null)).toBe(partArticle(part1, 1));
  });
});
