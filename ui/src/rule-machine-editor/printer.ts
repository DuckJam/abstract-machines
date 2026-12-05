/** Term / machine -> rule-language text. Inverse of parser.ts (up to whitespace and comments). */
import type { Binding, Machine, Rule, Term } from './model';

const isConsNode = (t: Term) => t.k === 'con' && t.name === 'Cons' && t.args.length === 2;

export function printTerm(t: Term): string {
  switch (t.k) {
    case 'hole':
      return '?';
    case 'wild':
      return '_';
    case 'var':
      return t.name;
    case 'int':
      return String(t.value);
    case 'bool':
      return String(t.value);
    case 'call':
      return `${t.name}(${t.args.map(printTerm).join(', ')})`;
    case 'con': {
      if (t.name === 'Nil' && t.args.length === 0) return '[]';
      if (t.name === 'Pair' && t.args.length === 2) return `(${printTerm(t.args[0])}, ${printTerm(t.args[1])})`;
      if (isConsNode(t)) {
        // proper list  ->  [a, b, c]
        const items: Term[] = [];
        let cur: Term = t;
        while (isConsNode(cur) && cur.k === 'con') {
          items.push(cur.args[0]);
          cur = cur.args[1];
        }
        if (cur.k === 'con' && cur.name === 'Nil' && cur.args.length === 0)
          return `[${items.map(printTerm).join(', ')}]`;
        // improper:  a :: b :: tail   (a head that is itself a :: chain needs parentheses)
        const head = (h: Term) => {
          const s = printTerm(h);
          return isConsNode(h) && !s.startsWith('[') ? `(${s})` : s;
        };
        return items.map(head).join(' :: ') + ' :: ' + printTerm(cur);
      }
      return t.args.length === 0 ? t.name : `${t.name}(${t.args.map(printTerm).join(', ')})`;
    }
  }
}

const bindings = (bs: Binding[]) => bs.map((b) => `${b.register} = ${printTerm(b.term)}`);

export function printRule(r: Rule): string {
  const lines = [`rule ${r.name}:`, `  ${bindings(r.lhs).join(', ')}`, `  => ${bindings(r.rhs).join(', ')}`];
  if (r.guard) lines.push(`  when ${printTerm(r.guard)}`);
  return lines.join('\n');
}

export function printMachine(m: Machine): string {
  const out = [`machine ${m.name}`, `registers ${m.registers.map((r) => r.name).join(', ')}`];
  out.push(`init\n  ${bindings(m.init).join(',\n  ')}`);
  if (m.final.length) out.push(`final\n  ${bindings(m.final).join(',\n  ')}`);
  return [out.join('\n'), ...m.rules.map(printRule)].join('\n\n') + '\n';
}
