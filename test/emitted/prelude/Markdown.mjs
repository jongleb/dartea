import * as Dartea_markdown from "./Dartea_markdown.mjs";
import * as Maybe from "./Maybe.mjs";
const defaultOptions = { defaultHighlighting: Maybe.Nothing, githubFlavored: Maybe.Just({ breaks: false, tables: false }), sanitize: true, smartypants: false };
const toHtml = (eta1, eta2) => Dartea_markdown.$$Markdown$toHtml(defaultOptions, eta1, eta2);
const toHtmlWith = Dartea_markdown.$$Markdown$toHtml;
const Options = ($a0, $a1, $a2, $a3) => ({ defaultHighlighting: $a1, githubFlavored: $a0, sanitize: $a2, smartypants: $a3 });
export { Options, defaultOptions, toHtml, toHtmlWith };
