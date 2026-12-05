import { con, nil, v } from './model';
import type { Machine, Role, Term } from './model';
import { parseMachine } from './parser';

/** The building blocks a machine is assembled from. */
export interface ComponentKind {
  role: Role;
  label: string;
  defaultName: string;
  /** What the register starts out holding. */
  defaultInit: () => Term;
  blurb: string;
}

export const COMPONENTS: ComponentKind[] = [
  { role: 'control', label: 'Control expression', defaultName: 'C', defaultInit: () => v('$prog'), blurb: 'the term being evaluated' },
  { role: 'environment', label: 'Environment', defaultName: 'E', defaultInit: nil, blurb: 'variable bindings, a list of (name, value) pairs' },
  { role: 'stack', label: 'Stack', defaultName: 'S', defaultInit: nil, blurb: 'a stack of values' },
  { role: 'kontinuation', label: 'Kontinuation', defaultName: 'K', defaultInit: nil, blurb: 'a stack of frames: what to do next' },
  { role: 'store', label: 'Store / heap', defaultName: 'H', defaultInit: nil, blurb: 'mutable memory' },
  { role: 'dump', label: 'Dump', defaultName: 'D', defaultInit: nil, blurb: 'saved machine states (SECD)' },
  { role: 'other', label: 'Other register', defaultName: 'R', defaultInit: nil, blurb: 'anything else' },
];

export const componentFor = (role: Role) => COMPONENTS.find((c) => c.role === role) ?? COMPONENTS[COMPONENTS.length - 1];

/** A name for a new register that is not already taken (C, C2, C3 ...). */
export function freshRegisterName(base: string, taken: string[]): string {
  if (!taken.includes(base)) return base;
  for (let i = 2; ; i++) if (!taken.includes(base + i)) return base + i;
}

export function blankMachine(): Machine {
  return {
    name: 'my-machine',
    registers: [
      { name: 'C', role: 'control' },
      { name: 'E', role: 'environment' },
      { name: 'K', role: 'kontinuation' },
    ],
    init: [
      { register: 'C', term: v('$prog') },
      { register: 'E', term: nil() },
      { register: 'K', term: nil() },
    ],
    final: [],
    rules: [],
  };
}

/** Call-by-value CEK machine for the lambda calculus with integers and booleans. */
export const CEK_SOURCE = `# CEK machine: Control, Environment, Kontinuation.
# C holds a term to evaluate, or Val(v) once it is a value.
machine cek
registers C, E, K
init C = $prog, E = [], K = []
final C = Val(_), K = []

rule lit:   C = Lit(n)                  => C = Val(n)
rule bool:  C = Bool(b)                 => C = Val(b)
rule var:   C = Var(x), E = e           => C = Val(lookup(x, e))
rule abs:   C = Abs(x, b), E = e        => C = Val(Clos(x, b, e))

# application: evaluate the function, then the argument, then call
rule app:     C = App(f, a), E = e, K = k   => C = f, K = Arg(a, e) :: k
rule arg:     C = Val(f), K = Arg(a, e) :: k => C = a, E = e, K = Call(f) :: k
rule call:    C = Val(w), K = Call(Clos(x, b, e)) :: k
                                        => C = b, E = (x, w) :: e, K = k

# binary operators: left operand, then right operand, then combine
rule binop:   C = BinOp(op, l, r), E = e, K = k => C = l, K = Left(op, r, e) :: k
rule left:    C = Val(a), K = Left(op, r, e) :: k => C = r, E = e, K = Right(op, a) :: k
rule right:   C = Val(b), K = Right(op, a) :: k   => C = Val(binop(op, a, b)), K = k
`;

export interface Preset {
  id: string;
  label: string;
  make: () => Machine;
}

export const PRESETS: Preset[] = [
  { id: 'blank', label: 'Blank (C, E, K)', make: blankMachine },
  {
    id: 'cek',
    label: 'CEK machine (call-by-value λ)',
    make: () => {
      const r = parseMachine(CEK_SOURCE);
      if (!r.ok) throw new Error('built-in CEK preset failed to parse: ' + r.error.message);
      const { pos: _pos, ...m } = r.machine;
      return { ...m, rules: m.rules.map(({ pos: _p, ...rule }) => rule) };
    },
  },
];

export { con };
