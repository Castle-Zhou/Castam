export function computeUnclosedDelimiterDepth(text: string): number {
  let depth = 0;
  let inString = false;
  let inChar = false;
  let inLineComment = false;
  let inBlockComment = false;
  let escaped = false;

  for (let i = 0; i < text.length; i += 1) {
    const ch = text[i];
    const next = i + 1 < text.length ? text[i + 1] : '';

    if (inLineComment) {
      if (ch === '\n' || ch === '\r') {
        inLineComment = false;
      }
      continue;
    }

    if (inBlockComment) {
      if (ch === '*' && next === '/') {
        inBlockComment = false;
        i += 1;
      }
      continue;
    }

    if (inString) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === '"') {
        inString = false;
      }
      continue;
    }

    if (inChar) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === "'") {
        inChar = false;
      }
      continue;
    }

    if (ch === '/' && next === '/') {
      inLineComment = true;
      i += 1;
      continue;
    }
    if (ch === '/' && next === '*') {
      inBlockComment = true;
      i += 1;
      continue;
    }
    if (ch === '"') {
      inString = true;
      continue;
    }
    if (ch === "'") {
      inChar = true;
      continue;
    }
    if (ch === '{' || ch === '[' || ch === '(') {
      depth += 1;
    } else if (ch === '}' || ch === ']' || ch === ')') {
      depth = Math.max(0, depth - 1);
    }
  }

  return depth;
}

function stripTrailingLineComment(line: string): string {
  let inString = false;
  let inChar = false;
  let escaped = false;
  for (let i = 0; i < line.length; i += 1) {
    const ch = line[i];
    const next = i + 1 < line.length ? line[i + 1] : '';
    if (inString) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === '"') {
        inString = false;
      }
      continue;
    }
    if (inChar) {
      if (escaped) {
        escaped = false;
      } else if (ch === '\\') {
        escaped = true;
      } else if (ch === "'") {
        inChar = false;
      }
      continue;
    }
    if (ch === '"') {
      inString = true;
    } else if (ch === "'") {
      inChar = true;
    } else if (ch === '/' && next === '/') {
      return line.slice(0, i);
    }
  }
  return line;
}

function leadingIndentWidth(line: string, tabSize: number): number {
  let width = 0;
  for (let i = 0; i < line.length; i += 1) {
    if (line[i] === ' ') {
      width += 1;
    } else if (line[i] === '\t') {
      width += tabSize;
    } else {
      break;
    }
  }
  return width;
}

function makeIndent(spaces: number, tabSize: number, insertSpaces: boolean): string {
  const clamped = Math.max(0, spaces);
  if (insertSpaces) {
    return ' '.repeat(clamped);
  }
  return '\t'.repeat(Math.floor(clamped / Math.max(1, tabSize)));
}

function findPrevCodeLineIndex(lines: string[], fromIndex: number): number {
  for (let i = fromIndex; i >= 0; i -= 1) {
    const trimmed = stripTrailingLineComment(lines[i]).trim();
    if (trimmed.length > 0) {
      return i;
    }
  }
  return -1;
}

function isExpressionContinuationLine(trimmedCode: string): boolean {
  if (
    /(\{|\[|\(|=>|<-|=|,|\bthen|\belse!?|\bin|\|>|<\||&&|\|\||[+\-*/%])$/.test(
      trimmedCode
    )
  ) {
    return true;
  }
  if (/^(@|<\|)/.test(trimmedCode)) {
    return true;
  }
  if (/^let!?\b/.test(trimmedCode) && !/\bin\b/.test(trimmedCode)) {
    return true;
  }
  return false;
}

function findMatchingOpenBraceLine(lines: string[], closeLineIndex: number): number {
  let braceBalance = 0;
  for (let lineIdx = closeLineIndex; lineIdx >= 0; lineIdx -= 1) {
    const code = stripTrailingLineComment(lines[lineIdx]);
    let inString = false;
    let inChar = false;
    for (let i = code.length - 1; i >= 0; i -= 1) {
      const ch = code[i];
      const prev = i > 0 ? code[i - 1] : '';
      if (inString) {
        if (ch === '"' && prev !== '\\') {
          inString = false;
        }
        continue;
      }
      if (inChar) {
        if (ch === "'" && prev !== '\\') {
          inChar = false;
        }
        continue;
      }
      if (ch === '"') {
        inString = true;
      } else if (ch === "'") {
        inChar = true;
      } else if (ch === '}') {
        braceBalance += 1;
      } else if (ch === '{') {
        braceBalance -= 1;
        if (braceBalance === 0) {
          return lineIdx;
        }
      }
    }
  }
  return -1;
}

function resolveAfterElseIndent(
  lines: string[],
  elseLineIndex: number,
  fallbackSpaces: number,
  tabSize: number
): number {
  const elseIndent = leadingIndentWidth(lines[elseLineIndex], tabSize);
  let matchingIfIndex = -1;
  for (let i = elseLineIndex - 1; i >= 0; i -= 1) {
    const code = stripTrailingLineComment(lines[i]);
    const trimmed = code.trim();
    if (trimmed.length === 0) {
      continue;
    }
    const indent = leadingIndentWidth(lines[i], tabSize);
    if (indent < elseIndent) {
      break;
    }
    if (indent === elseIndent && /^if\b/.test(trimmed)) {
      matchingIfIndex = i;
      break;
    }
  }
  if (matchingIfIndex > 0) {
    const aboveIfIdx = findPrevCodeLineIndex(lines, matchingIfIndex - 1);
    if (aboveIfIdx >= 0) {
      const aboveCode = stripTrailingLineComment(lines[aboveIfIdx]).trim();
      const aboveIndent = leadingIndentWidth(lines[aboveIfIdx], tabSize);
      if (aboveIndent < elseIndent && /\bthen$/.test(aboveCode)) {
        return aboveIndent;
      }
    }
  }
  return fallbackSpaces;
}

export function computeEnterTargetIndent(
  linesThroughPrevLine: string[],
  tabSize: number,
  insertSpaces: boolean
): string | undefined {
  if (linesThroughPrevLine.length === 0) {
    return undefined;
  }
  const prevIndex = linesThroughPrevLine.length - 1;
  const prevLine = linesThroughPrevLine[prevIndex];
  const prevCode = stripTrailingLineComment(prevLine).trim();
  if (prevCode.length === 0) {
    return undefined;
  }

  const depth = computeUnclosedDelimiterDepth(linesThroughPrevLine.join('\n'));
  const baseSpaces = depth * tabSize;

  if (/^\}$/.test(prevCode)) {
    const openIdx = findMatchingOpenBraceLine(linesThroughPrevLine, prevIndex);
    if (openIdx >= 0) {
      const openCode = stripTrailingLineComment(linesThroughPrevLine[openIdx]).trim();
      if (/^\{/.test(openCode) && openIdx > 0) {
        const beforeOpenIdx = findPrevCodeLineIndex(linesThroughPrevLine, openIdx - 1);
        if (beforeOpenIdx >= 0) {
          const beforeCode = stripTrailingLineComment(
            linesThroughPrevLine[beforeOpenIdx]
          ).trim();
          const beforeIndent = leadingIndentWidth(
            linesThroughPrevLine[beforeOpenIdx],
            tabSize
          );
          const openIndent = leadingIndentWidth(linesThroughPrevLine[openIdx], tabSize);
          if (openIndent > beforeIndent) {
            if (/\bthen$/.test(beforeCode)) {
              return makeIndent(beforeIndent, tabSize, insertSpaces);
            }
            if (/\belse$/.test(beforeCode)) {
              return makeIndent(
                resolveAfterElseIndent(
                  linesThroughPrevLine,
                  beforeOpenIdx,
                  baseSpaces,
                  tabSize
                ),
                tabSize,
                insertSpaces
              );
            }
          }
        }
      }
    }
    return makeIndent(baseSpaces, tabSize, insertSpaces);
  }

  if (!isExpressionContinuationLine(prevCode)) {
    const headerIdx = findPrevCodeLineIndex(linesThroughPrevLine, prevIndex - 1);
    if (headerIdx >= 0) {
      const headerCode = stripTrailingLineComment(linesThroughPrevLine[headerIdx]).trim();
      const headerIndent = leadingIndentWidth(linesThroughPrevLine[headerIdx], tabSize);
      const prevIndent = leadingIndentWidth(prevLine, tabSize);
      if (prevIndent > headerIndent) {
        if (/\bthen$/.test(headerCode)) {
          return makeIndent(headerIndent, tabSize, insertSpaces);
        }
        if (/\belse$/.test(headerCode)) {
          return makeIndent(
            resolveAfterElseIndent(
              linesThroughPrevLine,
              headerIdx,
              baseSpaces,
              tabSize
            ),
            tabSize,
            insertSpaces
          );
        }
      }
    }
  }

  return undefined;
}
