/**
 * Pure editing operations on a Machine. The UI never mutates; every edit is
 * `machine => machine`, which is what makes undo/redo trivial.
 */
import {
  BUILTIN_CONS, PRIMITIVES,
  call, cloneTerm, con, getAt, hole, int, isRegisterName, nil, setAt, termCons, termVars, v, wild,
} from './model';
import type { Binding, Machine, Role, Rule, Side, Term } from './model';
import { componentFor, freshRegisterName } from './presets';

// ------------------------------------------------------------------ addresses

export type Section = 'init' | 'final' | 'lhs' | 'rhs' | 'guard';

/** Points at one node: which root term (section/rule/entry) and the path down into it. */
export interface Addr {
  sec: Section;
  rule?: number;
  entry?: number;
  path: number[];
}

export const sideOf = (a: Pick<Addr, 'sec'>): Side =>
  a.sec === 'lhs' || a.sec === 'final' ? 'pattern' : 'template';

export const addrKey = (a: Addr) => `${a.sec}:${a.rule ?? ''}:${a.entry ?? ''}:${a.path.join('.')}`;

const sameRoot = (a: Addr, b: Addr) => a.sec === b.sec && a.rule === b.rule && a.entry === b.entry;
const isPrefix = (p: number[], q: number[]) => p.length <= q.length && p.every((x, i) => q[i] === x);

function rootOf(m: Machine, a: Addr): Term {
  switch (a.sec) {
    case 'init':
      return m.init[a.entry!].term;
    case 'final':
      return m.final[a.entry!].term;
    case 'lhs':
      return m.rules[a.rule!].lhs[a.entry!].term;
    case 'rhs':
      return m.rules[a.rule!].rhs[a.entry!].term;
    case 'guard':
      return m.rules[a.rule!].guard!;
  }
}

const replaceAt = <T>(xs: T[], i: number, f: (x: T) => T) => xs.map((x, j) => (j === i ? f(x) : x));

function withRoot(m: Machine, a: Addr, t: Term): Machine {
  const upd = (bs: Binding[]) => replaceAt(bs, a.entry!, (b) => ({ ...b, term: t }));
  switch (a.sec) {
    case 'init':
      return { ...m, init: upd(m.init) };
    case 'final':
      return { ...m, final: upd(m.final) };
    case 'lhs':
      return { ...m, rules: replaceAt(m.rules, a.rule!, (r) => ({ ...r, lhs: upd(r.lhs) })) };
    case 'rhs':
      return { ...m, rules: replaceAt(m.rules, a.rule!, (r) => ({ ...r, rhs: upd(r.rhs) })) };
    case 'guard':
      return { ...m, rules: replaceAt(m.rules, a.rule!, (r) => ({ ...r, guard: t })) };
  }
}

export const getTerm = (m: Machine, a: Addr): Term => getAt(rootOf(m, a), a.path);
export const setTerm = (m: Machine, a: Addr, t: Term): Machine =>
  withRoot(m, a, setAt(rootOf(m, a), a.path, t));

export type Payload = { from: 'slot'; addr: Addr } | { from: 'palette'; term: Term };

/**
 * Drop a block onto a slot.
 *  - from the palette: the slot is replaced by a copy
 *  - from another slot: the two blocks SWAP (so dropping onto an empty slot moves)
 *  - with `copy` (Alt/Option held): the slot is replaced by a copy, source untouched
 * Returns null when the drop is impossible (a block onto its own descendant).
 */
export function applyDrop(m: Machine, p: Payload, target: Addr, copy: boolean): Machine | null {
  if (p.from === 'palette') return setTerm(m, target, cloneTerm(p.term));
  const src = p.addr;
  if (sameRoot(src, target)) {
    if (src.path.join('.') === target.path.join('.')) return m;
    if (isPrefix(src.path, target.path) || isPrefix(target.path, src.path)) return null;
  }
  const s = getTerm(m, src);
  const t = getTerm(m, target);
  if (copy) return setTerm(m, target, cloneTerm(s));
  return setTerm(setTerm(m, target, s), src, t);
}

// --------------------------------------------------------------- registers

export function addComponent(m: Machine, role: Role): Machine {
  const kind = componentFor(role);
  const name = freshRegisterName(kind.defaultName, m.registers.map((r) => r.name));
  return {
    ...m,
    registers: [...m.registers, { name, role }],
    init: [...m.init, { register: name, term: kind.defaultInit() }],
  };
}

export function renameRegister(m: Machine, from: string, to: string): Machine {
  const ren = (bs: Binding[]) => bs.map((b) => (b.register === from ? { ...b, register: to } : b));
  return {
    ...m,
    registers: m.registers.map((r) => (r.name === from ? { ...r, name: to } : r)),
    init: ren(m.init),
    final: ren(m.final),
    rules: m.rules.map((r) => ({ ...r, lhs: ren(r.lhs), rhs: ren(r.rhs) })),
  };
}

export const setRegisterRole = (m: Machine, name: string, role: Role): Machine => ({
  ...m,
  registers: m.registers.map((r) => (r.name === name ? { ...r, role } : r)),
});

/** Removes the register and every binding that mentions it. */
export function removeRegister(m: Machine, name: string): Machine {
  const drop = (bs: Binding[]) => bs.filter((b) => b.register !== name);
  return {
    ...m,
    registers: m.registers.filter((r) => r.name !== name),
    init: drop(m.init),
    final: drop(m.final),
    rules: m.rules.map((r) => ({ ...r, lhs: drop(r.lhs), rhs: drop(r.rhs) })),
  };
}

/** Why `name` can't be used as the new name of a register, or null if it can. */
export function registerNameProblem(m: Machine, current: string, name: string): string | null {
  if (!isRegisterName(name)) return 'Use letters, digits, _ or \' and start with a letter (not a keyword).';
  if (name !== current && m.registers.some((r) => r.name === name)) return `${name} already exists.`;
  return null;
}

// ----------------------------------------------------------------- bindings

export type BindingSection = 'init' | 'final' | 'lhs' | 'rhs';

function mapBindings(m: Machine, sec: BindingSection, rule: number | undefined, f: (bs: Binding[]) => Binding[]): Machine {
  if (sec === 'init') return { ...m, init: f(m.init) };
  if (sec === 'final') return { ...m, final: f(m.final) };
  return { ...m, rules: replaceAt(m.rules, rule!, (r) => ({ ...r, [sec]: f(r[sec]) })) };
}

export function addBinding(m: Machine, sec: BindingSection, rule: number | undefined, register: string): Machine {
  const role = m.registers.find((r) => r.name === register)?.role ?? 'other';
  const term: Term =
    sec === 'init' ? componentFor(role).defaultInit() : sec === 'rhs' ? hole() : wild();
  return mapBindings(m, sec, rule, (bs) => [...bs, { register, term }]);
}

export const removeBinding = (m: Machine, sec: BindingSection, rule: number | undefined, entry: number) =>
  mapBindings(m, sec, rule, (bs) => bs.filter((_, i) => i !== entry));

export const setBindingRegister = (m: Machine, sec: BindingSection, rule: number | undefined, entry: number, register: string) =>
  mapBindings(m, sec, rule, (bs) => replaceAt(bs, entry, (b) => ({ ...b, register })));

// -------------------------------------------------------------------- rules

export function addRule(m: Machine): Machine {
  const taken = m.rules.map((r) => r.name);
  let n = m.rules.length + 1;
  while (taken.includes(`rule${n}`)) n++;
  const reg = (m.registers.find((r) => r.role === 'control') ?? m.registers[0])?.name;
  const rule: Rule = {
    name: `rule${n}`,
    lhs: reg ? [{ register: reg, term: wild() }] : [],
    rhs: reg ? [{ register: reg, term: hole() }] : [],
    guard: null,
  };
  return { ...m, rules: [...m.rules, rule] };
}

export function duplicateRule(m: Machine, i: number): Machine {
  const taken = m.rules.map((r) => r.name);
  let name = `${m.rules[i].name}-copy`;
  for (let n = 2; taken.includes(name); n++) name = `${m.rules[i].name}-copy${n}`;
  const copy: Rule = JSON.parse(JSON.stringify({ ...m.rules[i], pos: undefined, name }));
  return { ...m, rules: [...m.rules.slice(0, i + 1), copy, ...m.rules.slice(i + 1)] };
}

export const removeRule = (m: Machine, i: number): Machine => ({ ...m, rules: m.rules.filter((_, j) => j !== i) });

/** Rule order matters (the first rule that applies fires), so rules can be reordered. */
export function moveRule(m: Machine, i: number, delta: -1 | 1): Machine {
  const j = i + delta;
  if (j < 0 || j >= m.rules.length) return m;
  const rules = [...m.rules];
  [rules[i], rules[j]] = [rules[j], rules[i]];
  return { ...m, rules };
}

export const renameRule = (m: Machine, i: number, name: string): Machine => ({
  ...m,
  rules: replaceAt(m.rules, i, (r) => ({ ...r, name })),
});

export const setGuard = (m: Machine, i: number, guard: Term | null): Machine => ({
  ...m,
  rules: replaceAt(m.rules, i, (r) => ({ ...r, guard })),
});

/** Variables bound by a rule's left-hand side, in order of appearance. */
export function boundVars(r: Rule): string[] {
  return [...new Set(r.lhs.flatMap((b) => termVars(b.term)))].filter((x) => !x.startsWith('$'));
}

// -------------------------------------------------------------------- misc

/** Editing in blocks invalidates any text positions the parser attached. */
export function stripPos(m: Machine): Machine {
  const { pos: _p, ...rest } = m;
  return { ...rest, rules: m.rules.map(({ pos: _q, ...r }) => r) };
}

/** Keep roles the user picked when the machine is re-parsed from text. */
export function mergeRoles(next: Machine, prev: Machine): Machine {
  return {
    ...next,
    registers: next.registers.map((r) => {
      const old = prev.registers.find((p) => p.name === r.name);
      return old ? { ...r, role: old.role } : r;
    }),
  };
}

// ------------------------------------------------------------------ palette

export interface PaletteItem {
  label?: string;
  term: Term;
  hint: string;
}
export interface PaletteGroup {
  title: string;
  items: PaletteItem[];
}

const holes = (n: number) => Array.from({ length: n }, hole);

export function paletteGroups(m: Machine, extraCons: Record<string, number>): PaletteGroup[] {
  // constructors the machine already uses (not part of the built-in encoding)
  const used: Record<string, number> = { ...extraCons };
  const scan = (t: Term) => termCons(t).forEach(([c, n]) => { if (!(c in BUILTIN_CONS) && !(c in used)) used[c] = n; });
  [...m.init, ...m.final].forEach((b) => scan(b.term));
  m.rules.forEach((r) => {
    [...r.lhs, ...r.rhs].forEach((b) => scan(b.term));
    if (r.guard) scan(r.guard);
  });
  const c = (name: string): PaletteItem => ({
    term: con(name, ...holes(BUILTIN_CONS[name] ?? used[name] ?? 0)),
    hint: `constructor with ${BUILTIN_CONS[name] ?? used[name] ?? 0} argument(s)`,
  });
  return [
    {
      title: 'Basics',
      items: [
        { term: wild(), hint: 'wildcard: matches anything (left side only)' },
        { term: v('x'), hint: 'variable: binds on the left, reads on the right (double-click to rename)' },
        { term: int(0), hint: 'integer (double-click to change)' },
        { term: v('$prog'), hint: 'the program being run (init only)' },
      ],
    },
    {
      title: 'Lists & pairs',
      items: [
        { term: nil(), hint: 'empty list' },
        { term: con('Cons', hole(), hole()), hint: 'head :: tail' },
        { term: con('Pair', hole(), hole()), hint: '(a, b)' },
        c('true'),
        c('false'),
      ],
    },
    {
      title: 'Program syntax',
      items: ['Lit', 'Bool', 'Var', 'Abs', 'App', 'BinOp', 'Val', 'If', 'Closure', 'Add', 'Sub', 'Mul', 'Lt'].map(c),
    },
    ...(Object.keys(used).length
      ? [{ title: 'Your constructors', items: Object.keys(used).sort().map(c) }]
      : []),
    {
      title: 'Primitives (right side)',
      items: Object.entries(PRIMITIVES).map(([name, n]) => ({
        term: call(name, ...holes(n)),
        hint: `built-in function of ${n} arguments`,
      })),
    },
  ];
}
