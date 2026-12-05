/**
 * Static checks on a machine: a port of src/rules/validate.ml, plus the
 * checks that the text parser enforces implicitly but the block editor can
 * bypass (e.g. dropping `_` onto the right-hand side, or leaving a slot empty).
 */
import {
  BUILTIN_CONS, PRIMITIVES,
  countKind, isConName, isLowerName, isRegisterName, termCalls, termCons, termVars,
} from './model';
import type { Machine, Pos, Rule, Term } from './model';

export type Severity = 'error' | 'warning';

export interface Diag {
  sev: Severity;
  msg: string;
  /** Which part of the machine the message is about. */
  where: { section: 'machine' | 'registers' | 'init' | 'final' | 'rule'; rule?: string };
  /** Source position (only when the machine came from the text editor). */
  pos?: Pos;
}

// ---------------------------------------------------------------- unification
// Used to ask: could some state match both rules?

type U =
  | { u: 'var'; x: string }
  | { u: 'int'; n: number }
  | { u: 'bool'; value: boolean }
  | { u: 'con'; c: string; args: U[] };

function toU(prefix: string): (t: Term) => U {
  let n = 0;
  const go = (t: Term): U => {
    switch (t.k) {
      case 'wild':
      case 'hole':
        return { u: 'var', x: `${prefix}_${++n}` };
      case 'var':
        return { u: 'var', x: `${prefix}.${t.name}` };
      case 'int':
        return { u: 'int', n: t.value };
      case 'bool':
        return { u: 'bool', value: t.value };
      case 'con':
        return { u: 'con', c: t.name, args: t.args.map(go) };
      case 'call': // not legal in a pattern; treat as unconstrained
        return { u: 'var', x: `${prefix}_${++n}` };
    }
  };
  return go;
}

type Subst = Map<string, U>;

function walk(s: Subst, t: U): U {
  while (t.u === 'var') {
    const next = s.get(t.x);
    if (!next) break;
    t = next;
  }
  return t;
}

function occurs(s: Subst, x: string, t: U): boolean {
  const w = walk(s, t);
  if (w.u === 'var') return w.x === x;
  if (w.u === 'int') return false;
  if (w.u === 'bool') return false;
  return w.args.some((a) => occurs(s, x, a));
}

function unify(s: Subst, a: U, b: U): Subst | null {
  const wa = walk(s, a);
  const wb = walk(s, b);
  if (wa.u === 'var' && wb.u === 'var' && wa.x === wb.x) return s;
  if (wa.u === 'var' || wb.u === 'var') {
    const [x, t] = wa.u === 'var' ? [wa.x, wb] : [(wb as { x: string }).x, wa];
    if (occurs(s, x, t)) return null;
    const s2 = new Map(s);
    s2.set(x, t);
    return s2;
  }
  if (wa.u === 'int' && wb.u === 'int') return wa.n === wb.n ? s : null;
  if (wa.u === 'bool' && wb.u === 'bool') return wa.value === wb.value ? s : null;
  if (wa.u === 'con' && wb.u === 'con') {
    if (wa.c !== wb.c || wa.args.length !== wb.args.length) return null;
    let cur: Subst | null = s;
    for (let i = 0; i < wa.args.length && cur; i++) cur = unify(cur, wa.args[i], wb.args[i]);
    return cur;
  }
  return null;
}

/** Registers constrained by only one rule are free, so only shared registers need to unify. */
export function patternsOverlap(a: Rule, b: Rule): boolean {
  const ca = toU('a');
  const cb = toU('b');
  const ua = a.lhs.map((e) => [e.register, ca(e.term)] as const);
  const ub = b.lhs.map((e) => [e.register, cb(e.term)] as const);
  let s: Subst | null = new Map();
  for (const [reg, ta] of ua) {
    const other = ub.find(([r]) => r === reg);
    if (other && s) s = unify(s, ta, other[1]);
  }
  return s !== null;
}

// ------------------------------------------------------------------ the checks

const uniq = <T>(xs: T[]) => [...new Set(xs)].sort();

export function validate(m: Machine): Diag[] {
  const diags: Diag[] = [];
  const add = (sev: Severity, where: Diag['where'], pos: Pos | undefined, msg: string) =>
    diags.push({ sev, where, pos, msg });
  const err = (where: Diag['where'], pos: Pos | undefined, msg: string) => add('error', where, pos, msg);
  const warn = (where: Diag['where'], pos: Pos | undefined, msg: string) => add('warning', where, pos, msg);

  const regNames = m.registers.map((r) => r.name);
  const regKnown = (r: string) => regNames.includes(r);

  const wMachine = { section: 'machine' } as const;
  const wRegs = { section: 'registers' } as const;
  const wInit = { section: 'init' } as const;
  const wFinal = { section: 'final' } as const;

  // names
  if (!isRegisterName(m.name)) err(wMachine, m.pos?.machine, `"${m.name}" is not a valid machine name`);
  if (m.registers.length === 0) err(wRegs, m.pos?.machine, 'a machine needs at least one register');
  const seenRegs = new Set<string>();
  for (const r of regNames) {
    if (!isRegisterName(r)) err(wRegs, m.pos?.machine, `"${r}" is not a valid register name`);
    if (seenRegs.has(r)) err(wRegs, m.pos?.machine, `register ${r} is declared twice`);
    seenRegs.add(r);
  }

  // constructor arities must be consistent everywhere
  const arities = new Map<string, [number, string]>(
    Object.entries(BUILTIN_CONS).map(([c, n]) => [c, [n, 'the built-in encoding']]),
  );
  const noteCon = (where: Diag['where'], pos: Pos | undefined, label: string, c: string, n: number) => {
    const known = arities.get(c);
    if (!known) arities.set(c, [n, label]);
    else if (known[0] !== n)
      warn(where, pos, `constructor ${c} is used with ${n} argument(s) in ${label} but ${known[0]} in ${known[1]}`);
  };
  const checkCall = (where: Diag['where'], pos: Pos | undefined, label: string, f: string, n: number) => {
    const arity = PRIMITIVES[f];
    if (arity === undefined) err(where, pos, `${label}: unknown primitive ${f}`);
    else if (arity !== n) err(where, pos, `${label}: ${f} takes ${arity} argument(s), not ${n}`);
  };
  /** Checks that apply to any term, independent of side. */
  const checkShape = (where: Diag['where'], pos: Pos | undefined, label: string, t: Term) => {
    const holes = countKind(t, 'hole');
    if (holes) err(where, pos, `${label}: ${holes} empty slot(s) — fill or remove them`);
    for (const [c] of termCons(t))
      if (!isConName(c)) err(where, pos, `${label}: "${c}" is not a valid constructor name (must start upper-case)`);
    const walkVars = (x: Term): void => {
      if (x.k === 'var' && !(x.name.startsWith('$') ? /^\$[A-Za-z0-9_']+$/.test(x.name) : isLowerName(x.name)))
        err(where, pos, `${label}: "${x.name}" is not a valid variable name`);
      if (x.k === 'con' || x.k === 'call') x.args.forEach(walkVars);
    };
    walkVars(t);
  };

  // ---- per-rule checks
  const ruleNames = new Set<string>();
  for (const r of m.rules) {
    const where = { section: 'rule', rule: r.name } as const;
    const pos = r.pos;
    const label = `rule ${r.name}`;
    if (!isLowerName(r.name) && !isConName(r.name) && !isRegisterName(r.name))
      err(where, pos, `"${r.name}" is not a valid rule name`);
    if (ruleNames.has(r.name)) err(where, pos, `duplicate rule name ${r.name}`);
    ruleNames.add(r.name);

    if (r.lhs.length === 0) err(where, pos, `${label}: needs at least one register on the left`);
    if (r.rhs.length === 0)
      err(where, pos, `${label}: needs at least one register on the right (otherwise it changes nothing and would loop)`);

    for (const e of r.lhs)
      if (!regKnown(e.register)) err(where, pos, `${label}: unknown register ${e.register} on the left`);
    for (const e of r.rhs)
      if (!regKnown(e.register)) err(where, pos, `${label}: unknown register ${e.register} on the right`);
    const dup = (side: string, items: { register: string }[]) => {
      const seen = new Set<string>();
      for (const e of items) {
        if (seen.has(e.register)) err(where, pos, `${label}: register ${e.register} appears twice on the ${side}`);
        seen.add(e.register);
      }
    };
    dup('left', r.lhs);
    dup('right', r.rhs);

    // side-specific legality (the text parser raises these as syntax errors)
    for (const e of r.lhs) {
      if (countKind(e.term, 'call')) err(where, pos, `${label}: primitive calls cannot appear in a pattern (${e.register})`);
      checkShape(where, pos, label, e.term);
    }
    const templates = [...r.rhs.map((e) => e.term), ...(r.guard ? [r.guard] : [])];
    for (const t of templates) {
      if (countKind(t, 'wild')) err(where, pos, `${label}: '_' cannot appear on the right-hand side or in the guard`);
      checkShape(where, pos, label, t);
    }

    const lhsVars = r.lhs.flatMap((e) => termVars(e.term));
    const used = templates.flatMap(termVars);
    for (const x of uniq(used)) {
      if (x.startsWith('$')) err(where, pos, `${label}: ${x} can only be used in init`);
      else if (!lhsVars.includes(x))
        err(where, pos, `${label}: variable ${x} is used on the right but never bound on the left`);
    }
    for (const x of uniq(lhsVars)) {
      if (x.startsWith('$')) {
        err(where, pos, `${label}: ${x} can only be used in init`);
        continue;
      }
      const count = lhsVars.filter((y) => y === x).length;
      if (count === 1 && !used.includes(x) && !x.startsWith('_'))
        warn(where, pos, `${label}: variable ${x} is bound but never used (write _ if intended)`);
    }
    for (const [f, n] of templates.flatMap(termCalls)) checkCall(where, pos, label, f, n);
    for (const [c, n] of [...r.lhs.flatMap((e) => termCons(e.term)), ...templates.flatMap(termCons)])
      noteCon(where, pos, label, c, n);
  }

  // ---- init: every register set exactly once; only $prog is available
  if (m.init.length === 0) err(wInit, m.pos?.init, 'init: needs at least one register');
  const seenInit = new Set<string>();
  for (const e of m.init) {
    if (!regKnown(e.register)) err(wInit, m.pos?.init, `init: unknown register ${e.register}`);
    if (seenInit.has(e.register)) err(wInit, m.pos?.init, `init: register ${e.register} is set twice`);
    seenInit.add(e.register);
    if (countKind(e.term, 'wild')) err(wInit, m.pos?.init, `init: '_' cannot appear on the right-hand side`);
    checkShape(wInit, m.pos?.init, 'init', e.term);
    for (const x of uniq(termVars(e.term))) {
      if (x === '$prog') continue;
      if (x.startsWith('$')) err(wInit, m.pos?.init, `init: unknown variable ${x} (the program is $prog)`);
      else err(wInit, m.pos?.init, `init: variable ${x} is unbound (only $prog exists here)`);
    }
    for (const [f, n] of termCalls(e.term)) checkCall(wInit, m.pos?.init, 'init', f, n);
    for (const [c, n] of termCons(e.term)) noteCon(wInit, m.pos?.init, 'init', c, n);
  }
  for (const r of regNames)
    if (!seenInit.has(r)) err(wInit, m.pos?.init, `init: register ${r} is never initialised`);

  // ---- final (patterns)
  const seenFinal = new Set<string>();
  for (const e of m.final) {
    if (!regKnown(e.register)) err(wFinal, m.pos?.final, `final: unknown register ${e.register}`);
    if (seenFinal.has(e.register)) err(wFinal, m.pos?.final, `final: register ${e.register} appears twice`);
    seenFinal.add(e.register);
    if (countKind(e.term, 'call')) err(wFinal, m.pos?.final, 'final: primitive calls cannot appear in a pattern');
    checkShape(wFinal, m.pos?.final, 'final', e.term);
    if (termVars(e.term).some((x) => x.startsWith('$')))
      err(wFinal, m.pos?.final, 'final: $-variables can only be used in init');
    for (const [c, n] of termCons(e.term)) noteCon(wFinal, m.pos?.final, 'final', c, n);
  }

  // ---- overlapping rules: the earlier one wins, so flag the pair
  for (let i = 0; i < m.rules.length; i++)
    for (let j = i + 1; j < m.rules.length; j++) {
      const ri = m.rules[i];
      const rj = m.rules[j];
      if (ri.guard === null && ri.lhs.length && rj.lhs.length && patternsOverlap(ri, rj))
        warn(
          { section: 'rule', rule: rj.name },
          rj.pos,
          `rule ${rj.name} can match the same states as the earlier rule ${ri.name}, which takes priority`,
        );
    }

  return diags.sort(
    (a, b) => (a.pos?.line ?? 0) - (b.pos?.line ?? 0) || (a.pos?.col ?? 0) - (b.pos?.col ?? 0),
  );
}

export const hasErrors = (ds: Diag[]) => ds.some((d) => d.sev === 'error');
