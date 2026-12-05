/**
 * Hand-written lexer + recursive-descent parser: a port of src/rules/syntax.ml.
 * Every error carries an exact line and column.
 *
 * Differences from the OCaml original (both for the block editor):
 *  - `?` is accepted as an empty slot, so a half-built machine round-trips
 *    between blocks and text. validate.ts reports it as an error.
 *  - register roles are guessed from the register name (C, E, S, K ...).
 */
import {
  KEYWORDS,
  bool, con, hole, int, v, wild, call, cons, nil,
} from './model';
import type { Binding, Machine, Pos, Register, Role, Rule, Term, Side } from './model';

export class SyntaxError_ extends Error {
  pos: Pos;

  constructor(pos: Pos, message: string) {
    super(message);
    this.pos = pos;
  }
}

type Tok =
  | { t: 'lident'; s: string }
  | { t: 'uident'; s: string }
  | { t: 'meta'; s: string }
  | { t: 'num'; n: number }
  | { t: 'sym'; s: string }
  | { t: 'underscore' }
  | { t: 'eof' };
interface Located {
  tok: Tok;
  at: Pos;
}

const describe = (t: Tok): string => {
  switch (t.t) {
    case 'lident':
    case 'uident':
      return `'${t.s}'`;
    case 'meta':
      return t.s;
    case 'num':
      return String(t.n);
    case 'sym':
      return `'${t.s}'`;
    case 'underscore':
      return "'_'";
    case 'eof':
      return 'end of input';
  }
};

const isLower = (c: string) => c >= 'a' && c <= 'z';
const isUpper = (c: string) => c >= 'A' && c <= 'Z';
const isDigit = (c: string) => c >= '0' && c <= '9';
const isIdentChar = (c: string) => isLower(c) || isUpper(c) || isDigit(c) || c === '_' || c === "'";

export function tokenize(s: string): Located[] {
  const n = s.length;
  const toks: Located[] = [];
  let line = 1;
  let bol = 0;
  const posAt = (i: number): Pos => ({ line, col: i - bol + 1 });
  let i = 0;
  while (i < n) {
    const c = s[i];
    const at = posAt(i);
    if (c === '\n') {
      line++;
      i++;
      bol = i;
    } else if (c === ' ' || c === '\t' || c === '\r') {
      i++;
    } else if (c === '#') {
      while (i < n && s[i] !== '\n') i++;
    } else if (isDigit(c) || (c === '-' && i + 1 < n && isDigit(s[i + 1]))) {
      let j = i + 1;
      while (j < n && isDigit(s[j])) j++;
      const text = s.slice(i, j);
      const k = Number(text);
      if (!Number.isSafeInteger(k)) throw new SyntaxError_(at, 'number too large: ' + text);
      toks.push({ tok: { t: 'num', n: k }, at });
      i = j;
    } else if (isLower(c) || isUpper(c) || c === '_') {
      let j = i + 1;
      for (;;) {
        if (j < n && isIdentChar(s[j])) j++;
        else if (j + 1 < n && s[j] === '-' && (isLower(s[j + 1]) || isUpper(s[j + 1]))) j += 2;
        else break;
      }
      const word = s.slice(i, j);
      toks.push({
        tok:
          word === '_' ? { t: 'underscore' } : isUpper(c) ? { t: 'uident', s: word } : { t: 'lident', s: word },
        at,
      });
      i = j;
    } else if (c === '$') {
      let j = i + 1;
      while (j < n && isIdentChar(s[j])) j++;
      if (j === i + 1) throw new SyntaxError_(at, "expected a name after '$'");
      toks.push({ tok: { t: 'meta', s: s.slice(i, j) }, at });
      i = j;
    } else if (c === ':' && s[i + 1] === ':') {
      toks.push({ tok: { t: 'sym', s: '::' }, at });
      i += 2;
    } else if (c === '=' && s[i + 1] === '>') {
      toks.push({ tok: { t: 'sym', s: '=>' }, at });
      i += 2;
    } else if ('()[],=:?'.includes(c)) {
      toks.push({ tok: { t: 'sym', s: c }, at });
      i++;
    } else {
      throw new SyntaxError_(at, `unexpected character '${c}'`);
    }
  }
  toks.push({ tok: { t: 'eof' }, at: posAt(n) });
  return toks;
}

// A term before we know whether it is a pattern or a template.
type Raw =
  | { d: 'hole'; p: Pos }
  | { d: 'wild'; p: Pos }
  | { d: 'id'; name: string; p: Pos }
  | { d: 'int'; n: number; p: Pos }
  | { d: 'bool'; value: boolean; p: Pos }
  | { d: 'con'; name: string; args: Raw[]; p: Pos }
  | { d: 'call'; name: string; args: Raw[]; p: Pos };

function convert(r: Raw, side: Side): Term {
  switch (r.d) {
    case 'hole':
      return hole();
    case 'wild':
      if (side === 'template') throw new SyntaxError_(r.p, "'_' cannot appear on the right-hand side");
      return wild();
    case 'id':
      if (side === 'pattern' && r.name.startsWith('$'))
        throw new SyntaxError_(r.p, `${r.name} can only be used in init`);
      return v(r.name);
    case 'int':
      return int(r.n);
    case 'bool':
      if (side === 'template') throw new SyntaxError_(r.p, 'boolean literals can only appear in patterns');
      return bool(r.value);
    case 'con':
      return con(r.name, ...r.args.map((a) => convert(a, side)));
    case 'call':
      if (side === 'pattern')
        throw new SyntaxError_(r.p, `${r.name}(...) is a primitive call and cannot appear in a pattern`);
      return call(r.name, ...r.args.map((a) => convert(a, side)));
  }
}

class Parser {
  toks: Located[];
  idx = 0;
  constructor(src: string) {
    this.toks = tokenize(src);
  }
  peek = () => this.toks[this.idx];
  advance() {
    if (this.idx < this.toks.length - 1) this.idx++;
  }
  isSym = (s: string) => {
    const t = this.peek().tok;
    return t.t === 'sym' && t.s === s;
  };
  isKw = (k: string) => {
    const t = this.peek().tok;
    return t.t === 'lident' && t.s === k;
  };
  expectSym(s: string) {
    const t = this.peek();
    if (this.isSym(s)) this.advance();
    else throw new SyntaxError_(t.at, `expected '${s}' but found ${describe(t.tok)}`);
  }
  expectKw(k: string) {
    const t = this.peek();
    if (this.isKw(k)) this.advance();
    else throw new SyntaxError_(t.at, `expected '${k}' but found ${describe(t.tok)}`);
  }
  name(): string {
    const t = this.peek();
    if (t.tok.t === 'lident' || t.tok.t === 'uident') {
      this.advance();
      return t.tok.s;
    }
    throw new SyntaxError_(t.at, `expected a name but found ${describe(t.tok)}`);
  }

  term(): Raw {
    const hd = this.atom();
    const t = this.peek();
    if (this.isSym('::')) {
      this.advance();
      const tl = this.term();
      return { d: 'con', name: 'Cons', args: [hd, tl], p: t.at };
    }
    return hd;
  }

  atom(): Raw {
    const t = this.peek();
    const k = t.tok;
    switch (k.t) {
      case 'num':
        this.advance();
        return { d: 'int', n: k.n, p: t.at };
      case 'underscore':
        this.advance();
        return { d: 'wild', p: t.at };
      case 'meta':
        this.advance();
        return { d: 'id', name: k.s, p: t.at };
      case 'lident': {
        if (KEYWORDS.includes(k.s))
          throw new SyntaxError_(t.at, `unexpected keyword '${k.s}' where a term was expected`);
        this.advance();
        if (k.s === 'true' || k.s === 'false')
          return { d: 'bool', value: k.s === 'true', p: t.at };
        if (this.isSym('(')) {
          this.advance();
          return { d: 'call', name: k.s, args: this.commaList(')'), p: t.at };
        }
        return { d: 'id', name: k.s, p: t.at };
      }
      case 'uident': {
        this.advance();
        if (this.isSym('(')) {
          this.advance();
          return { d: 'con', name: k.s, args: this.commaList(')'), p: t.at };
        }
        return { d: 'con', name: k.s, args: [], p: t.at };
      }
      case 'sym':
        if (k.s === '?') {
          this.advance();
          return { d: 'hole', p: t.at };
        }
        if (k.s === '[') {
          this.advance();
          const items = this.commaList(']');
          return items.reduceRight<Raw>((tl, h) => ({ d: 'con', name: 'Cons', args: [h, tl], p: h.p }), {
            d: 'con', name: 'Nil', args: [], p: t.at,
          });
        }
        if (k.s === '(') {
          this.advance();
          const items = this.commaList(')');
          if (items.length === 1) return items[0];
          if (items.length === 2) return { d: 'con', name: 'Pair', args: items, p: t.at };
          if (items.length === 0) throw new SyntaxError_(t.at, 'empty parentheses');
          throw new SyntaxError_(t.at, 'tuples have at most two components; nest them, e.g. (a, (b, c))');
        }
    }
    throw new SyntaxError_(t.at, `expected a term but found ${describe(k)}`);
  }

  commaList(close: string): Raw[] {
    if (this.isSym(close)) {
      this.advance();
      return [];
    }
    const acc = [this.term()];
    for (;;) {
      const t = this.peek();
      if (this.isSym(',')) {
        this.advance();
        acc.push(this.term());
      } else if (this.isSym(close)) {
        this.advance();
        return acc;
      } else {
        throw new SyntaxError_(t.at, `expected ',' or '${close}' but found ${describe(t.tok)}`);
      }
    }
  }

  /** REG = term, REG = term, ... */
  assignList(side: Side): Binding[] {
    const one = (): Binding => {
      const t = this.peek();
      if ((t.tok.t === 'lident' || t.tok.t === 'uident') && !KEYWORDS.includes(t.tok.s)) {
        const register = t.tok.s;
        this.advance();
        this.expectSym('=');
        return { register, term: convert(this.term(), side) };
      }
      throw new SyntaxError_(t.at, `expected a register name (like S = ...) but found ${describe(t.tok)}`);
    };
    const out = [one()];
    while (this.isSym(',')) {
      this.advance();
      out.push(one());
    }
    return out;
  }

  machine(): Machine {
    const mpos = this.peek().at;
    this.expectKw('machine');
    const name = this.name();
    this.expectKw('registers');
    const names = [this.name()];
    while (this.isSym(',')) {
      this.advance();
      names.push(this.name());
    }
    const ipos = this.peek().at;
    this.expectKw('init');
    const init = this.assignList('template');
    const fpos = this.peek().at;
    let final: Binding[] = [];
    if (this.isKw('final')) {
      this.advance();
      final = this.assignList('pattern');
    }
    const rules: Rule[] = [];
    while (this.isKw('rule')) {
      const at = this.peek().at;
      this.advance();
      const rname = this.name();
      this.expectSym(':');
      const lhs = this.assignList('pattern');
      this.expectSym('=>');
      const rhs = this.assignList('template');
      let guard: Term | null = null;
      if (this.isKw('when')) {
        this.advance();
        guard = convert(this.term(), 'template');
      }
      rules.push({ name: rname, lhs, rhs, guard, pos: at });
    }
    const t = this.peek();
    if (t.tok.t !== 'eof')
      throw new SyntaxError_(t.at, `expected 'rule' or end of input but found ${describe(t.tok)}`);
    return {
      name,
      registers: names.map<Register>((n) => ({ name: n, role: guessRole(n) })),
      init,
      final,
      rules,
      pos: { machine: mpos, init: ipos, final: fpos },
    };
  }
}

export function guessRole(name: string): Role {
  const n = name.toLowerCase();
  if (['c', 'control', 'ctrl', 'expr', 'code'].includes(n)) return 'control';
  if (['e', 'env', 'environment'].includes(n)) return 'environment';
  if (['s', 'stack'].includes(n)) return 'stack';
  if (['k', 'kont', 'kontinuation', 'cont', 'continuation'].includes(n)) return 'kontinuation';
  if (['h', 'heap', 'store', 'sigma', 'mem'].includes(n)) return 'store';
  if (['d', 'dump'].includes(n)) return 'dump';
  return 'other';
}

export type ParseResult =
  | { ok: true; machine: Machine }
  | { ok: false; error: { pos: Pos; message: string } };

export function parseMachine(src: string): ParseResult {
  try {
    return { ok: true, machine: new Parser(src).machine() };
  } catch (e) {
    if (e instanceof SyntaxError_) return { ok: false, error: { pos: e.pos, message: e.message } };
    throw e;
  }
}

/** Parse a single term typed into a slot of the block editor. */
export function parseTermText(
  src: string,
  side: Side,
): { ok: true; term: Term } | { ok: false; message: string } {
  try {
    const p = new Parser(src);
    const raw = p.term();
    const t = p.peek();
    if (t.tok.t !== 'eof') throw new SyntaxError_(t.at, `unexpected ${describe(t.tok)} after the term`);
    return { ok: true, term: convert(raw, side) };
  } catch (e) {
    if (e instanceof SyntaxError_) return { ok: false, message: `col ${e.pos.col}: ${e.message}` };
    throw e;
  }
}

// keep the unused-import linter quiet for helpers re-exported for convenience
export { cons, nil };
