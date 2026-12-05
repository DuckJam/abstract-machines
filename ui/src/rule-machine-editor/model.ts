/**
 * Data model for the abstract-machine rule language.
 *
 * Mirrors src/rules/term.ml, but patterns and templates share ONE `Term` type
 * so that the block editor can move a block from one side of a rule to the
 * other. Which node kinds are legal on which side is enforced by validate.ts
 * (and by the parser), exactly like the OCaml tool does.
 *
 * Textual form (see parser.ts):
 *   machine NAME
 *   registers A, B, C
 *   init A = term, B = term
 *   final A = pattern, ...                  (optional)
 *   rule NAME: A = pattern, ... => A = term, ... [when term]
 */

export interface Pos {
  line: number;
  col: number;
}

/** A node of the term tree. `hole` is an empty slot in the block editor. */
export type Term =
  | { k: 'hole' }
  | { k: 'wild' } //                                   _        (patterns only)
  | { k: 'var'; name: string } //                      x, $prog ($prog: init only)
  | { k: 'int'; value: number } //                     42
  | { k: 'bool'; value: boolean } //                    true, false (patterns only)
  | { k: 'con'; name: string; args: Term[] } //        Con, Con(t, ...), [], h :: t, (a, b)
  | { k: 'call'; name: string; args: Term[] }; //      prim(t, ...)   (templates only)

export type Side = 'pattern' | 'template';

/**
 * What a register is *for*. Purely editor metadata (colours, defaults); the
 * rule language itself only knows register names.
 */
export type Role =
  | 'control'
  | 'environment'
  | 'stack'
  | 'kontinuation'
  | 'store'
  | 'dump'
  | 'other';

export interface Register {
  name: string;
  role: Role;
}

/** `REG = term` */
export interface Binding {
  register: string;
  term: Term;
}

export interface Rule {
  name: string;
  lhs: Binding[];
  rhs: Binding[];
  guard: Term | null;
  pos?: Pos;
}

export interface Machine {
  name: string;
  registers: Register[];
  init: Binding[];
  final: Binding[];
  rules: Rule[];
  /** Source positions; only present on machines produced by the text parser. */
  pos?: { machine: Pos; init: Pos; final: Pos };
}

// ---------------------------------------------------------------- constructors

export const hole = (): Term => ({ k: 'hole' });
export const wild = (): Term => ({ k: 'wild' });
export const v = (name: string): Term => ({ k: 'var', name });
export const int = (value: number): Term => ({ k: 'int', value });
export const bool = (value: boolean): Term => ({ k: 'bool', value });
export const con = (name: string, ...args: Term[]): Term => ({ k: 'con', name, args });
export const call = (name: string, ...args: Term[]): Term => ({ k: 'call', name, args });
export const nil = (): Term => con('Nil');
export const cons = (h: Term, t: Term): Term => con('Cons', h, t);

export const KEYWORDS = ['machine', 'registers', 'init', 'final', 'rule', 'when'];

/** Built-in primitives and their arities (src/rules/primitives.ml). */
export const PRIMITIVES: Record<string, number> = {
  lookup: 2,
  binop: 3,
  if: 3,
  add: 2,
  sub: 2,
  mul: 2,
  lt: 2,
  eq: 2,
};

/** Constructors of the built-in program encoding (src/rules/encode.ml). */
export const BUILTIN_CONS: Record<string, number> = {
  Cons: 2, Nil: 0, Pair: 2, True: 0, False: 0,
  Lit: 1, Bool: 1, Var: 1, Abs: 2, App: 2, BinOp: 3,
  Val: 1, If: 3, Closure: 3,
  Add: 0, Sub: 0, Mul: 0, Lt: 0,
};

// ---------------------------------------------------------------- tree helpers

export function cloneTerm(t: Term): Term {
  return JSON.parse(JSON.stringify(t)) as Term;
}

export function getAt(t: Term, path: number[]): Term {
  let cur = t;
  for (const i of path) {
    if ((cur.k !== 'con' && cur.k !== 'call') || !cur.args[i]) {
      throw new Error('bad term path');
    }
    cur = cur.args[i];
  }
  return cur;
}

export function setAt(t: Term, path: number[], repl: Term): Term {
  if (path.length === 0) return repl;
  if (t.k !== 'con' && t.k !== 'call') throw new Error('bad term path');
  const [i, ...rest] = path;
  return { ...t, args: t.args.map((a, j) => (j === i ? setAt(a, rest, repl) : a)) };
}

export function mapTerm(t: Term, f: (t: Term) => Term): Term {
  const inner: Term =
    t.k === 'con' || t.k === 'call' ? { ...t, args: t.args.map((a) => mapTerm(a, f)) } : t;
  return f(inner);
}

export function termVars(t: Term): string[] {
  switch (t.k) {
    case 'var':
      return [t.name];
    case 'con':
    case 'call':
      return t.args.flatMap(termVars);
    default:
      return [];
  }
}

export function termCons(t: Term): [string, number][] {
  if (t.k === 'con') return [[t.name, t.args.length], ...t.args.flatMap(termCons)];
  if (t.k === 'call') return t.args.flatMap(termCons);
  return [];
}

export function termCalls(t: Term): [string, number][] {
  if (t.k === 'call') return [[t.name, t.args.length], ...t.args.flatMap(termCalls)];
  if (t.k === 'con') return t.args.flatMap(termCalls);
  return [];
}

export function countKind(t: Term, kind: Term['k']): number {
  const own = t.k === kind ? 1 : 0;
  return t.k === 'con' || t.k === 'call'
    ? own + t.args.reduce((n, a) => n + countKind(a, kind), 0)
    : own;
}

/** True for `Name`, a valid constructor name (starts upper-case). */
export const isConName = (s: string) => /^[A-Z][A-Za-z0-9_']*(-[A-Za-z][A-Za-z0-9_']*)*$/.test(s);
/** Variables, primitives, register & rule names (lower-case or `_x`), not `_` or keywords. */
export const isLowerName = (s: string) =>
  s !== '_' && !KEYWORDS.includes(s) && /^[a-z_][A-Za-z0-9_']*(-[A-Za-z][A-Za-z0-9_']*)*$/.test(s);
/** Register names may start upper- or lower-case (C, E, K, sigma). */
export const isRegisterName = (s: string) =>
  !KEYWORDS.includes(s) && /^[A-Za-z][A-Za-z0-9_']*(-[A-Za-z][A-Za-z0-9_']*)*$/.test(s);

// ----------------------------------------------------------------- JSON format

export const FILE_FORMAT = 'abstract-machine-rules';
export const FILE_VERSION = 1;

export interface MachineFile {
  format: typeof FILE_FORMAT;
  version: number;
  name: string;
  registers: Register[];
  init: Binding[];
  final: Binding[];
  rules: { name: string; lhs: Binding[]; rhs: Binding[]; guard: Term | null }[];
  /** The same machine in the rule language, so `rl` (the OCaml tool) can run it. */
  source: string;
}

const ROLES: Role[] = ['control', 'environment', 'stack', 'kontinuation', 'store', 'dump', 'other'];

export function toFile(m: Machine, source: string): MachineFile {
  return {
    format: FILE_FORMAT,
    version: FILE_VERSION,
    name: m.name,
    registers: m.registers.map(({ name, role }) => ({ name, role })),
    init: m.init.map(({ register, term }) => ({ register, term })),
    final: m.final.map(({ register, term }) => ({ register, term })),
    rules: m.rules.map((r) => ({
      name: r.name,
      lhs: r.lhs.map(({ register, term }) => ({ register, term })),
      rhs: r.rhs.map(({ register, term }) => ({ register, term })),
      guard: r.guard,
    })),
    source,
  };
}

function checkTerm(t: unknown, where: string): Term {
  if (typeof t !== 'object' || t === null) throw new Error(`${where}: expected a term`);
  const o = t as Record<string, unknown>;
  switch (o.k) {
    case 'hole':
    case 'wild':
      return { k: o.k };
    case 'var':
      if (typeof o.name !== 'string') throw new Error(`${where}: variable without a name`);
      return { k: 'var', name: o.name };
    case 'int':
      if (typeof o.value !== 'number' || !Number.isInteger(o.value))
        throw new Error(`${where}: integer expected`);
      return { k: 'int', value: o.value };
    case 'bool':
      if (typeof o.value !== 'boolean') throw new Error(`${where}: boolean expected`);
      return { k: 'bool', value: o.value };
    case 'con':
    case 'call': {
      if (typeof o.name !== 'string' || !Array.isArray(o.args))
        throw new Error(`${where}: malformed ${o.k}`);
      return { k: o.k, name: o.name, args: o.args.map((a, i) => checkTerm(a, `${where}[${i}]`)) };
    }
    default:
      throw new Error(`${where}: unknown term kind ${String(o.k)}`);
  }
}

function checkBindings(x: unknown, where: string): Binding[] {
  if (!Array.isArray(x)) throw new Error(`${where}: expected a list`);
  return x.map((b, i) => {
    const o = b as Record<string, unknown>;
    if (!o || typeof o.register !== 'string') throw new Error(`${where}[${i}]: missing register`);
    return { register: o.register, term: checkTerm(o.term, `${where}[${i}]`) };
  });
}

/** Structural check of a parsed JSON value. Semantic problems are validate.ts's job. */
export function fromFile(x: unknown): { machine: Machine; source?: string } {
  const o = x as Record<string, unknown>;
  if (!o || typeof o !== 'object' || o.format !== FILE_FORMAT)
    throw new Error('Not an abstract-machine rules file.');
  if (typeof o.version === 'number' && o.version > FILE_VERSION)
    throw new Error(`File version ${o.version} is newer than this editor understands.`);
  if (typeof o.name !== 'string') throw new Error('Missing machine name.');
  if (!Array.isArray(o.registers)) throw new Error('Missing registers.');
  if (!Array.isArray(o.rules)) throw new Error('Missing rules.');
  const registers: Register[] = o.registers.map((r, i) => {
    const q = r as Record<string, unknown>;
    if (!q || typeof q.name !== 'string') throw new Error(`registers[${i}]: missing name`);
    return { name: q.name, role: ROLES.includes(q.role as Role) ? (q.role as Role) : 'other' };
  });
  const rules: Rule[] = o.rules.map((r, i) => {
    const q = r as Record<string, unknown>;
    if (!q || typeof q.name !== 'string') throw new Error(`rules[${i}]: missing name`);
    return {
      name: q.name,
      lhs: checkBindings(q.lhs, `rules[${i}].lhs`),
      rhs: checkBindings(q.rhs, `rules[${i}].rhs`),
      guard: q.guard == null ? null : checkTerm(q.guard, `rules[${i}].guard`),
    };
  });
  return {
    machine: {
      name: o.name,
      registers,
      init: checkBindings(o.init, 'init'),
      final: o.final == null ? [] : checkBindings(o.final, 'final'),
      rules,
    },
    source: typeof o.source === 'string' ? o.source : undefined,
  };
}
