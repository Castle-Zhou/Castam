export type HighlightFunction = (
  code: string,
  language: string,
  attrs?: string
) => string;

export interface MarkdownItLike {
  options: {
    highlight?: HighlightFunction;
  };
}

const KEYWORDS = new Set([
  "affine",
  "as",
  "choice",
  "decide",
  "do",
  "else",
  "erase",
  "export",
  "exportImpl",
  "if",
  "impl",
  "import",
  "importImpl",
  "impossible",
  "in",
  "interface",
  "let",
  "linear",
  "mutual",
  "namespace",
  "newtype",
  "oracle",
  "proof",
  "rewrite",
  "then",
  "total",
  "where"
]);

const TYPES = new Set([
  "TypeUniverse",
  "Type",
  "Unit",
  "Void",
  "Bool",
  "Nat",
  "Int",
  "Float",
  "String",
  "Char",
  "Int8",
  "Int16",
  "Int32",
  "Int64",
  "UInt8",
  "UInt16",
  "UInt32",
  "UInt64",
  "Float32",
  "Float64",
  "Equal",
  "Acc"
]);

const BOOLEANS = new Set(["True", "False"]);
const CASTAM_LANGUAGES = new Set(["ctm", "castam"]);

function escapeHtml(text: string): string {
  return text
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function span(className: string, text: string): string {
  return `<span class="${className}">${escapeHtml(text)}</span>`;
}

function isIdentifierStart(ch: string | undefined): boolean {
  return ch !== undefined && /[A-Za-z_]/.test(ch);
}

function isIdentifierPart(ch: string | undefined): boolean {
  return ch !== undefined && /[A-Za-z0-9_]/.test(ch);
}

function isWhitespace(ch: string | undefined): boolean {
  return ch !== undefined && /\s/.test(ch);
}

function looksLikeFunction(source: string, index: number): boolean {
  let i = index;
  while (i < source.length && isWhitespace(source[i])) {
    i++;
  }
  return source[i] === "(";
}

function looksLikeBinding(source: string, index: number): boolean {
  let i = index;
  while (i < source.length && isWhitespace(source[i])) {
    i++;
  }
  if (source.startsWith("<-", i)) {
    return true;
  }
  if (source[i] === ":") {
    return source[i + 1] !== "=";
  }
  if (source[i] === "=") {
    return source[i + 1] !== "=" && source[i + 1] !== ">";
  }
  return false;
}

function scanQuoted(source: string, start: number): number {
  const quote = source[start];
  let i = start + 1;
  while (i < source.length) {
    const ch = source[i];
    if (ch === "\\") {
      const next = source[i + 1];
      if (next === undefined || next === "\n" || next === "\r") {
        return i + 1;
      }
      i += 2;
      continue;
    }
    if (ch === quote) {
      return i + 1;
    }
    if (ch === "\n" || ch === "\r") {
      return i;
    }
    i++;
  }
  return i;
}

function scanNumber(source: string, start: number): number {
  let i = start;
  while (i < source.length && /[0-9]/.test(source[i])) {
    i++;
  }
  if (source[i] === ".") {
    i++;
    while (i < source.length && /[0-9]/.test(source[i])) {
      i++;
    }
  }
  return i;
}

export function highlightCastam(source: string): string {
  const output: string[] = [];
  let i = 0;
  while (i < source.length) {
    const ch = source[i];

    if (ch === "/" && source[i + 1] === "/") {
      let end = i + 2;
      while (
        end < source.length &&
        source[end] !== "\n" &&
        source[end] !== "\r"
      ) {
        end++;
      }
      output.push(span("hljs-comment", source.slice(i, end)));
      i = end;
      continue;
    }

    if (ch === "/" && source[i + 1] === "*") {
      let end = i + 2;
      while (
        end < source.length &&
        !(source[end] === "*" && source[end + 1] === "/")
      ) {
        end++;
      }
      if (end < source.length) {
        end += 2;
      }
      output.push(span("hljs-comment", source.slice(i, end)));
      i = end;
      continue;
    }

    if (ch === '"' || ch === "'") {
      const end = scanQuoted(source, i);
      output.push(span("hljs-string", source.slice(i, end)));
      i = end;
      continue;
    }

    if (ch >= "0" && ch <= "9") {
      const end = scanNumber(source, i);
      output.push(span("hljs-number", source.slice(i, end)));
      i = end;
      continue;
    }

    if (ch === "@" && isIdentifierStart(source[i + 1])) {
      let end = i + 2;
      while (end < source.length && isIdentifierPart(source[end])) {
        end++;
      }
      output.push(escapeHtml("@"));
      output.push(span("hljs-type", source.slice(i + 1, end)));
      i = end;
      continue;
    }

    if (isIdentifierStart(ch)) {
      let end = i + 1;
      while (end < source.length && isIdentifierPart(source[end])) {
        end++;
      }
      let text = source.slice(i, end);
      if ((text === "let" || text === "else") && source[end] === "!") {
        end++;
        text += "!";
      }

      let className: string | undefined;
      if (KEYWORDS.has(text) || text === "let!" || text === "else!") {
        className = "hljs-keyword";
      } else if (TYPES.has(text)) {
        className = "hljs-type";
      } else if (BOOLEANS.has(text)) {
        className = "hljs-literal";
      } else if (looksLikeFunction(source, end)) {
        className = "hljs-title";
      } else if (looksLikeBinding(source, end)) {
        className = "hljs-attr";
      } else if (text === "_") {
        className = "hljs-literal";
      }

      output.push(className ? span(className, text) : escapeHtml(text));
      i = end;
      continue;
    }

    if (ch === "?") {
      output.push(span("hljs-literal", ch));
      i++;
      continue;
    }

    output.push(escapeHtml(ch));
    i++;
  }
  return output.join("");
}

export function extendMarkdownIt(md: MarkdownItLike): MarkdownItLike {
  const originalHighlight = md.options.highlight;
  md.options.highlight = (code, language, attrs) => {
    const normalized = (language || "").trim().toLowerCase();
    if (CASTAM_LANGUAGES.has(normalized)) {
      return highlightCastam(code);
    }
    if (originalHighlight) {
      return originalHighlight(code, language, attrs);
    }
    return escapeHtml(code);
  };
  return md;
}
