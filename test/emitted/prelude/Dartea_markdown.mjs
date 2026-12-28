const $$mdRule = (strings, ...rules) =>
  new RegExp(String.raw(strings, ...rules.map(({ source }) => source.replace(/(^|[^[])\^/g, "$1"))));

const $$mdShift = (rule, group) => new RegExp(rule.source.replace("\\1", "\\" + group));

const $$mdTag =
  /(?!(?:a|em|strong|small|s|cite|q|dfn|abbr|data|time|code|var|samp|kbd|sub|sup|i|b|u|mark|ruby|rt|rp|bdi|bdo|span|br|wbr|ins|del|img)\b)\w+(?!:\/|[^\w\s@]*@)\b/;

const $$mdLine = /^( *[-*_]){3,} *(?:\n+|$)/;
const $$mdHeading = /^ *(#{1,6}) *([^\n]+?) *#* *(?:\n+|$)/;
const $$mdUnderlined = /^([^\n]+)\n *(=|-){2,} *(?:\n+|$)/;
const $$mdDefinition = /^ *\[([^\]]+)\]: *<?([^\s>]+)>?(?: +["(]([^\n]+)[")])? *(?:\n+|$)/;
const $$mdFences = /^ *(`{3,}|~{3,})[ \.]*(\S+)? *\n([\s\S]*?)\s*\1 *(?:\n+|$)/;
const $$mdQuote = $$mdRule`^( *>[^\n]+(\n(?!${$$mdDefinition})[^\n]+)*\n*)+`;

const $$mdList = $$mdRule`^( *)((?:[*+-]|\d+\.)) [\s\S]+?(?:\n+(?=\1?(?:[-*_] *){3,}(?:\n+|$))|\n+(?=${$$mdDefinition})|\n{2,}(?! )(?!\1(?:[*+-]|\d+\.) )\n*|\s*$)`;

const $$mdBreak = $$mdRule`${$$mdLine}|${$$mdHeading}|${$$mdUnderlined}|${$$mdQuote}|<${$$mdTag}|${$$mdDefinition}`;

const $$mdBlockRules = {
  newline: /^\n+/,
  code: /^( {4}[^\n]+\n*)+/,
  heading: $$mdHeading,
  underlined: $$mdUnderlined,
  line: $$mdLine,
  quote: $$mdQuote,
  list: $$mdList,
  html: $$mdRule`^ *(?:<!--[\s\S]*?--> *(?:\n|\s*$)|<(${$$mdTag})[\s\S]+?<\/\1> *(?:\n{2,}|\s*$)|<${$$mdTag}(?:"[^"]*"|'[^']*'|[^'">])*?> *(?:\n{2,}|\s*$))`,
  definition: $$mdDefinition,
  paragraph: $$mdRule`^((?:[^\n]+\n?(?!${$$mdBreak}))+)\n*`,
  text: /^[^\n]+/,
};

const $$mdBlockRulesGfm = {
  ...$$mdBlockRules,
  fences: $$mdFences,
  heading: /^ *(#{1,6}) +([^\n]+?) *#* *(?:\n+|$)/,
  paragraph: $$mdRule`^((?:[^\n]+\n?(?!${$$mdShift($$mdFences, 2)}|${$$mdShift($$mdList, 3)}|${$$mdBreak}))+)\n*`,
};

const $$mdBlockRulesTables = {
  ...$$mdBlockRulesGfm,
  bare: /^ *(\S.*\|.*)\n *([-:]+ *\|[-| :]*)\n((?:.*\|.*(?:\n|$))*)\n*/,
  table: /^ *\|(.+)\n *\|( *[-:]+[-| :]*)\n((?: *\|.*(?:\n|$))*)\n*/,
};

const $$mdInlineRules = {
  escape: /^\\([\\`*{}\[\]()#+\-.!_>])/,
  autolink: /^<([^ >]+(@|:\/)[^ >]+)>/,
  tag: /^<!--[\s\S]*?-->|^<\/?\w+(?:"[^"]*"|'[^']*'|[^'">])*?>/,
  link: /^!?\[((?:\[[^\]]*\]|[^\[\]]|\](?=[^\[]*\]))*)\]\(\s*<?([\s\S]*?)>?(?:\s+['"]([\s\S]*?)['"])?\s*\)/,
  reference: /^!?\[((?:\[[^\]]*\]|[^\[\]]|\](?=[^\[]*\]))*)\]\s*\[([^\]]*)\]/,
  shorthand: /^!?\[((?:\[[^\]]*\]|[^\[\]])*)\]/,
  strong: /^__([\s\S]+?)__(?!_)|^\*\*([\s\S]+?)\*\*(?!\*)/,
  em: /^\b_((?:[^_]|__)+?)_\b|^\*((?:\*\*|[\s\S])+?)\*(?!\*)/,
  code: /^(`+)\s*([\s\S]*?[^`])\s*\1(?!`)/,
  br: /^ {2,}\n(?!\s*$)/,
  text: /^[\s\S]+?(?=[\\<!\[_*`]| {2,}\n|$)/,
};

const $$mdInlineRulesGfm = {
  ...$$mdInlineRules,
  escape: /^\\([\\`*{}\[\]()#+\-.!_>~|])/,
  url: /^(https?:\/\/[^\s<]+[^<.,:;"')\]\s])/,
  del: /^~~(?=\S)([\s\S]*?\S)~~/,
  text: /^[\s\S]+?(?=[\\<!\[_*`~]|https?:\/\/| {2,}\n|$)/,
};

const $$mdInlineRulesBreaks = {
  ...$$mdInlineRulesGfm,
  br: /^ *\n(?!\s*$)/,
  text: /^[\s\S]+?(?=[\\<!\[_*`~]|https?:\/\/| *\n|$)/,
};

const $$mdQuoted = (text) =>
  text.replaceAll("<", "&lt;").replaceAll(">", "&gt;").replaceAll('"', "&quot;").replaceAll("'", "&#39;");

const $$mdLiteral = (text) => $$mdQuoted(text.replaceAll("&", "&amp;"));

const $$mdEscaped = (text) => $$mdQuoted(text.replace(/&(?!#?\w+;)/g, "&amp;"));

const $$mdMangled = (text) =>
  Array.from({ length: text.length }, (_, at) => {
    const code = text.charCodeAt(at);
    return "&#" + (Math.random() > 0.5 ? "x" + code.toString(16) : code) + ";";
  }).join("");

const $$mdSmart = (text) =>
  text
    .replaceAll("---", "\u2014")
    .replaceAll("--", "\u2013")
    .replace(/(^|[-\u2014/(\[{"\s])'/g, "$1\u2018")
    .replaceAll("'", "\u2019")
    .replace(/(^|[-\u2014/(\[{\u2018\s])"/g, "$1\u201c")
    .replaceAll('"', "\u201d")
    .replaceAll("...", "\u2026");

const $$mdSafe = (href) => {
  const plain = href.replace(/&(#\d+|#x[0-9A-Fa-f]+|\w+);?/g, (_, found) => {
    const name = found.toLowerCase();
    if (name === "colon") return ":";
    if (!name.startsWith("#")) return "";
    return String.fromCharCode(name[1] === "x" ? parseInt(name.slice(2), 16) : Number(name.slice(1)));
  });
  try {
    return !/^(javascript|vbscript|data):/i.test(decodeURIComponent(plain).replace(/[^\w:]/g, ""));
  } catch {
    return false;
  }
};

const $$mdTable = ([, header, align, body], row) => ({
  type: "table",
  header: header.replace(/^ *| *\| *$/g, "").split(/ *\| */),
  align: align
    .replace(/^ *|\| *$/g, "")
    .split(/ *\| */)
    .map((mark) => [[/^ *-+: *$/, "right"], [/^ *:-+: *$/, "center"], [/^ *:-+ *$/, "left"]].find(([rule]) => rule.test(mark))?.[1]),
  rows: body.replace(/\n$/, "").split("\n").map((line) => row(line).split(/ *\| */)),
});

const $$mdItems = (list, page) => {
  const items = list.match(/^( *)((?:[*+-]|\d+\.)) [^\n]*(?:\n(?!\1(?:[*+-]|\d+\.) )[^\n]*)*/gm);
  let apart = false;
  return items.map((item, at) => {
    const bare = item.replace(/^ *([*+-]|\d+\.) +/, "");
    const text = bare.includes("\n ")
      ? bare.replace(new RegExp("^ {1," + (item.length - bare.length) + "}", "gm"), "")
      : bare;
    const loose = apart || /\n\n(?!\s*$)/.test(text);
    if (at < items.length - 1) apart = text.endsWith("\n");
    return { type: loose || apart ? "loose" : "tight", nodes: $$mdBlocks(text, "item", page) };
  });
};

const $$mdBlocks = (source, place, page) => {
  const { rules, links, sanitize } = page;
  const nodes = [];
  let rest = source.replace(/^ +$/gm, "");
  let found;
  const take = (rule) => {
    found = rule?.exec(rest);
    if (found) rest = rest.slice(found[0].length);
    return found;
  };
  while (rest !== "") {
    if (take(rules.newline)) {
      if (found[0].length > 1) nodes.push({ type: "space" });
    } else if (take(rules.code)) {
      nodes.push({ type: "code", text: found[0].replace(/^ {4}/gm, "").replace(/\n+$/, "") });
    } else if (take(rules.fences)) {
      nodes.push({ type: "code", lang: found[2], text: found[3] });
    } else if (take(rules.heading)) {
      nodes.push({ type: "heading", depth: found[1].length, text: found[2] });
    } else if (place !== "item" && take(rules.bare)) {
      nodes.push($$mdTable(found, (line) => line));
    } else if (take(rules.underlined)) {
      nodes.push({ type: "heading", depth: found[2] === "=" ? 1 : 2, text: found[1] });
    } else if (take(rules.line)) {
      nodes.push({ type: "line" });
    } else if (take(rules.quote)) {
      const inside = found[0].replace(/^ *> ?/gm, "");
      nodes.push({ type: "quote", nodes: $$mdBlocks(inside, place === "item" ? "item" : "quote", page) });
    } else if (take(rules.list)) {
      nodes.push({ type: "list", tag: found[2].length > 1 ? "ol" : "ul", items: $$mdItems(found[0], page) });
    } else if (take(rules.html)) {
      const raw = ["pre", "script", "style"].includes(found[1]);
      nodes.push({ type: sanitize ? "paragraph" : raw ? "raw" : "html", text: found[0] });
    } else if (place === "page" && take(rules.definition)) {
      links.set(found[1].toLowerCase(), { href: found[2], title: found[3] });
    } else if (place !== "item" && take(rules.table)) {
      nodes.push($$mdTable(found, (line) => line.replace(/^ *\| *| *\| *$/g, "")));
    } else if (place !== "item" && take(rules.paragraph)) {
      nodes.push({ type: "paragraph", text: found[1].replace(/\n$/, "") });
    } else {
      take(rules.text);
      const last = nodes.at(-1);
      if (last?.type === "text") last.text += "\n" + found[0];
      else nodes.push({ type: "text", text: found[0] });
    }
  }
  return nodes;
};

const $$mdInline = (rules, links, { sanitize, smartypants }) => {
  let linked = false;
  const titled = (title) => (title ? ' title="' + $$mdEscaped(title) + '"' : "") + ">";
  const anchor = (href, title, text) =>
    sanitize && !$$mdSafe(href) ? "" : '<a href="' + href + '"' + titled(title) + text + "</a>";
  const linkage = (mark, inside, { href, title }) => {
    const image = mark.startsWith("!");
    const address = $$mdEscaped(href);
    linked = true;
    const text = image ? $$mdEscaped(inside) : output(inside);
    linked = false;
    return image ? '<img src="' + address + '" alt="' + text + '"' + titled(title) : anchor(address, title, text);
  };
  const output = (source) => {
    let rest = source;
    let made = "";
    let found;
    const take = (rule) => {
      found = rule?.exec(rest);
      if (found) rest = rest.slice(found[0].length);
      return found;
    };
    while (rest !== "") {
      if (take(rules.escape)) {
        made += found[1];
      } else if (take(rules.autolink)) {
        if (found[2] === "@") {
          const text = $$mdMangled(found[1][6] === ":" ? found[1].slice(7) : found[1]);
          made += anchor($$mdMangled("mailto:") + text, undefined, text);
        } else {
          const text = $$mdEscaped(found[1]);
          made += anchor(text, undefined, text);
        }
      } else if (!linked && take(rules.url)) {
        const text = $$mdEscaped(found[1]);
        made += anchor(text, undefined, text);
      } else if (take(rules.tag)) {
        if (!linked && /^<a /i.test(found[0])) linked = true;
        else if (linked && /^<\/a>/i.test(found[0])) linked = false;
        made += sanitize ? $$mdEscaped(found[0]) : found[0];
      } else if (take(rules.link)) {
        made += linkage(found[0], found[1], { href: found[2], title: found[3] });
      } else if (take(rules.reference) || take(rules.shorthand)) {
        const link = links.get((found[2] || found[1]).replace(/\s+/g, " ").toLowerCase());
        if (link === undefined) {
          made += found[0][0];
          rest = found[0].slice(1) + rest;
        } else {
          made += linkage(found[0], found[1], link);
        }
      } else if (take(rules.strong)) {
        made += "<strong>" + output(found[2] || found[1]) + "</strong>";
      } else if (take(rules.em)) {
        made += "<em>" + output(found[2] || found[1]) + "</em>";
      } else if (take(rules.code)) {
        made += "<code>" + $$mdLiteral(found[2]) + "</code>";
      } else if (take(rules.br)) {
        made += "<br>";
      } else if (take(rules.del)) {
        made += "<del>" + output(found[1]) + "</del>";
      } else {
        take(rules.text);
        made += $$mdEscaped(smartypants ? $$mdSmart(found[0]) : found[0]);
      }
    }
    return made;
  };
  return output;
};

const $$mdCode = (text, lang, defaultHighlighting) => {
  const named = lang || (defaultHighlighting === "Nothing" ? undefined : defaultHighlighting._0);
  const lit = typeof hljs !== "undefined" && named && hljs.listLanguages().includes(named);
  const colored = lit ? hljs.highlight(named, text, true).value : text;
  const shown = colored === text ? $$mdLiteral(text) : colored;
  return lang
    ? '<pre><code class="lang-' + $$mdLiteral(lang) + '">' + shown + "\n</code></pre>\n"
    : "<pre><code>" + shown + "\n</code></pre>";
};

const $$mdShown = (nodes, inline, options) => {
  const wrapped = (tag, inside) => "<" + tag + ">\n" + inside + "</" + tag + ">\n";
  const row = (tag, cells, align) =>
    wrapped(
      "tr",
      cells
        .map((cell, at) => {
          const text = inline(cell);
          return "<" + tag + (align[at] ? ' style="text-align:' + align[at] + '"' : "") + ">" + text + "</" + tag + ">\n";
        })
        .join(""),
    );
  const item = ({ type, nodes: inside }) =>
    "<li>" +
    inside.map((node) => (type === "tight" && node.type === "text" ? inline(node.text) : shown(node))).join("") +
    "</li>\n";
  const shown = (node) => {
    switch (node.type) {
      case "space":
        return "";
      case "line":
        return "<hr>\n";
      case "code":
        return $$mdCode(node.text, node.lang, options.defaultHighlighting);
      case "heading": {
        const id = node.text.toLowerCase().replace(/[^\w]+/g, "-");
        return "<h" + node.depth + ' id="' + id + '">' + inline(node.text) + "</h" + node.depth + ">\n";
      }
      case "quote":
        return wrapped("blockquote", node.nodes.map(shown).join(""));
      case "list":
        return wrapped(node.tag, node.items.map(item).join(""));
      case "table": {
        const head = wrapped("thead", row("th", node.header, node.align));
        const body = node.rows.map((cells) => row("td", cells, node.align)).join("");
        return wrapped("table", head + wrapped("tbody", body));
      }
      case "raw":
        return node.text;
      case "html":
        return inline(node.text);
      default:
        return "<p>" + inline(node.text) + "</p>\n";
    }
  };
  return nodes.map(shown).join("");
};

const $$markdown = (source, options) => {
  const flavored = options.githubFlavored === "Nothing" ? undefined : options.githubFlavored._0;
  const links = new Map();
  const blockRules = flavored === undefined ? $$mdBlockRules : flavored.tables ? $$mdBlockRulesTables : $$mdBlockRulesGfm;
  const inlineRules = flavored === undefined ? $$mdInlineRules : flavored.breaks ? $$mdInlineRulesBreaks : $$mdInlineRulesGfm;
  const text = source
    .replace(/\r\n|\r/g, "\n")
    .replaceAll("\t", "    ")
    .replaceAll("\u00a0", " ")
    .replaceAll("\u2424", "\n");
  const nodes = $$mdBlocks(text, "page", { rules: blockRules, links, sanitize: options.sanitize });
  return $$mdShown(nodes, $$mdInline(inlineRules, links, options), options);
};

const $$markdownPut = (element, { markdown, options }) => {
  element.innerHTML = $$markdown(markdown, options);
  return element;
};

const $$markdownRender = (model) => $$markdownPut(document.createElement("div"), model);

const $$markdownDiff = (before, after, element) => {
  if (before.markdown !== after.markdown || before.options !== after.options) $$markdownPut(element, after);
};

const $$Markdown$toHtml = (options, attributes, markdown) => {
  const facts = [];
  for (let rest = attributes; rest !== 0; rest = rest.tl) facts.push(rest.hd);
  return { TAG: "custom", attributes: facts, model: { options, markdown }, render: $$markdownRender, diff: $$markdownDiff };
};

export {
  $$Markdown$toHtml,
};
