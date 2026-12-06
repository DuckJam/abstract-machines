import { useMemo, useRef } from 'react';
import type { ChangeEvent, ReactNode, UIEvent } from 'react';
import type { Pos } from './model';

export interface TextMarker {
  pos: Pos;
  severity: 'error' | 'warning';
}

interface Token {
  from: number;
  to: number;
  kind: string;
}

interface Props {
  id: string;
  value: string;
  markers: TextMarker[];
  onChange(value: string): void;
}

const KEYWORDS = new Set(['machine', 'registers', 'init', 'final', 'rule', 'when']);
const SYMBOLS = new Set(['(', ')', '[', ']', ',', '=', ':']);

function isLetter(char: string | undefined) {
  return char !== undefined && /[A-Za-z]/.test(char);
}

function isNameChar(char: string | undefined) {
  return char !== undefined && /[A-Za-z0-9_']/.test(char);
}

function scan(source: string): Token[] {
  const tokens: Token[] = [];
  let index = 0;
  while (index < source.length) {
    const from = index;
    const char = source[index];
    if (/\s/.test(char)) {
      index++;
      continue;
    }

    let kind: string;
    if (char === '#') {
      while (index < source.length && source[index] !== '\n') index++;
      kind = 'comment';
    } else if (char === '$') {
      index++;
      while (isNameChar(source[index])) index++;
      kind = 'meta';
    } else if (/[0-9]/.test(char) || (char === '-' && /[0-9]/.test(source[index + 1] ?? ''))) {
      index++;
      while (/[0-9]/.test(source[index] ?? '')) index++;
      kind = 'literal';
    } else if (/[A-Za-z_]/.test(char)) {
      index++;
      while (isNameChar(source[index])) index++;
      while (source[index] === '-' && isLetter(source[index + 1])) {
        index += 2;
        while (isNameChar(source[index])) index++;
      }
      const word = source.slice(from, index);
      if (KEYWORDS.has(word)) kind = 'keyword';
      else if (word === 'true' || word === 'false') kind = 'literal';
      else if (word === '_') kind = 'wildcard';
      else if (isLetter(word[0]) && word[0] === word[0].toUpperCase()) kind = 'constructor';
      else if (/^\s*\(/.test(source.slice(index))) kind = 'call';
      else kind = 'variable';
    } else if (source.startsWith('::', index) || source.startsWith('=>', index)) {
      index += 2;
      kind = 'operator';
    } else {
      index++;
      kind =
        char === '='
          ? 'operator'
          : char === '?'
            ? 'hole'
            : SYMBOLS.has(char)
              ? 'punctuation'
              : 'invalid';
    }
    tokens.push({ from, to: index, kind });
  }
  return tokens;
}

function offsetAt(source: string, pos: Pos): number {
  let offset = 0;
  for (let line = 1; line < pos.line && offset < source.length; line++) {
    const newline = source.indexOf('\n', offset);
    if (newline < 0) return source.length;
    offset = newline + 1;
  }
  return Math.min(source.length, offset + Math.max(0, pos.col - 1));
}

function renderSource(source: string, tokens: Token[], markers: TextMarker[]) {
  const severities = new Map<number, TextMarker['severity']>();
  for (const marker of markers) {
    const offset = offsetAt(source, marker.pos);
    const existing = severities.get(offset);
    if (existing !== 'error') severities.set(offset, marker.severity);
  }

  const boundaries = new Set([0, source.length]);
  for (const token of tokens) {
    boundaries.add(token.from);
    boundaries.add(token.to);
  }
  for (const offset of severities.keys()) {
    boundaries.add(offset);
    if (offset < source.length) boundaries.add(offset + 1);
  }

  const points = [...boundaries].sort((a, b) => a - b);
  const parts: ReactNode[] = [];
  let tokenIndex = 0;
  for (let i = 0; i < points.length - 1; i++) {
    const from = points[i];
    const to = points[i + 1];
    if (from === to) continue;
    while (tokenIndex < tokens.length && tokens[tokenIndex].to <= from) tokenIndex++;
    const token = tokens[tokenIndex];
    const severity = severities.get(from);
    const text = source.slice(from, to);
    const classes = [
      token && token.from <= from && from < token.to ? `rm-syntax-${token.kind}` : '',
      severity ? `rm-syntax-${severity}` : '',
    ].filter(Boolean).join(' ');

    if (severity && text === '\n') {
      parts.push(
        <span key={from} className={`rm-syntax-caret rm-syntax-${severity}`} aria-hidden="true" />,
        '\n',
      );
    } else if (classes) {
      parts.push(<span key={from} className={classes}>{text}</span>);
    } else {
      parts.push(text);
    }
  }

  const eofSeverity = severities.get(source.length);
  if (eofSeverity) {
    parts.push(
      <span
        key="eof-marker"
        className={`rm-syntax-caret rm-syntax-${eofSeverity}`}
        aria-hidden="true"
      />,
    );
  }
  return parts.length > 0 ? parts : '\u200b';
}

export default function SyntaxHighlightedTextarea({ id, value, markers, onChange }: Props) {
  const highlightRef = useRef<HTMLPreElement>(null);
  const tokens = useMemo(() => scan(value), [value]);
  const highlighted = useMemo(
    () => renderSource(value, tokens, markers),
    [value, tokens, markers],
  );

  const onScroll = (event: UIEvent<HTMLTextAreaElement>) => {
    const highlight = highlightRef.current;
    if (highlight) {
      highlight.scrollTop = event.currentTarget.scrollTop;
      highlight.scrollLeft = event.currentTarget.scrollLeft;
    }
  };
  const onInput = (event: ChangeEvent<HTMLTextAreaElement>) => onChange(event.target.value);

  return (
    <div className="rm-code-editor">
      <pre ref={highlightRef} className="rm-code-highlight" aria-hidden="true">{highlighted}</pre>
      <textarea
        id={id}
        className="rm-textarea rm-code-input"
        value={value}
        spellCheck={false}
        wrap="off"
        onChange={onInput}
        onScroll={onScroll}
      />
    </div>
  );
}
