const $$regexList = (items) => {
  let list = 0;
  for (let index = items.length - 1; index >= 0; index--) list = { hd: items[index], tl: list };
  return list;
};

const $$regexMaybe = (submatch) => (submatch ? { _0: submatch } : "Nothing");

const $$Regex$never = /.^/;

const $$Regex$infinity = Infinity;

const $$Regex$fromStringWith = (options, pattern) => {
  const flags = "g" + (options.multiline ? "m" : "") + (options.caseInsensitive ? "i" : "");
  try {
    return { _0: new RegExp(pattern, flags) };
  } catch {
    return "Nothing";
  }
};

const $$Regex$contains = (re, text) => text.match(re) !== null;

const $$Regex$findAtMost = (n, re, text) => {
  const out = [];
  const lastIndex = re.lastIndex;
  let number = 0;
  let previous = -1;
  let result;
  while (number++ < n && (result = re.exec(text))) {
    if (previous === re.lastIndex) break;
    out.push({
      match: result[0],
      index: result.index,
      number,
      submatches: $$regexList(result.slice(1).map($$regexMaybe)),
    });
    previous = re.lastIndex;
  }
  re.lastIndex = lastIndex;
  return $$regexList(out);
};

const $$Regex$replaceAtMost = (n, re, replacer, text) => {
  let count = 0;
  return text.replace(re, (match, ...rest) => {
    if (count++ >= n) return match;
    const groups = typeof rest.at(-1) === "object" ? rest.slice(0, -3) : rest.slice(0, -2);
    const index = typeof rest.at(-1) === "object" ? rest.at(-3) : rest.at(-2);
    return replacer({
      match,
      index,
      number: count,
      submatches: $$regexList(groups.map($$regexMaybe)),
    });
  });
};

const $$Regex$splitAtMost = (n, re, text) => {
  const out = [];
  const restore = re.lastIndex;
  let start = re.lastIndex;
  while (n--) {
    const result = re.exec(text);
    if (!result) break;
    out.push(text.slice(start, result.index));
    start = re.lastIndex;
  }
  out.push(text.slice(start));
  re.lastIndex = restore;
  return $$regexList(out);
};

export {
  $$Regex$never,
  $$Regex$infinity,
  $$Regex$fromStringWith,
  $$Regex$contains,
  $$Regex$findAtMost,
  $$Regex$replaceAtMost,
  $$Regex$splitAtMost,
};
