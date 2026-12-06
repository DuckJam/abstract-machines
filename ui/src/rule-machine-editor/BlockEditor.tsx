/**
 * The "scratch-like" editor: every term is a nested block that shows its
 * rule-language text. Blocks can be
 *   - dragged from the palette into any slot            (replaces the slot)
 *   - dragged from slot to slot                          (the two SWAP; Alt = copy)
 *   - clicked in the palette, then clicked on a slot     (touch / keyboard friendly)
 *   - edited as text: double-click a block, type, Enter  (parsed by the real parser)
 */
import React, {
  createContext, useContext, useEffect, useMemo, useRef, useState,
} from 'react';
import { hole } from './model';
import type { Binding, Machine, Register, Role, Rule, Term } from './model';
import { parseTermText } from './parser';
import { printTerm } from './printer';
import { COMPONENTS } from './presets';
import { addrKey, boundVars, sideOf } from './ops';
import type { Addr, BindingSection, Payload, PaletteGroup } from './ops';
import type { Diag } from './validate';

// ------------------------------------------------------------------- context

export interface EditorApi {
  /** drag payload of the drag in progress (dataTransfer can't be read during dragover) */
  drag: React.MutableRefObject<Payload | null>;
  hover: string | null;
  setHover(k: string | null): void;
  armed: Term | null;
  setArmed(t: Term | null): void;
  drop(target: Addr, p: Payload, copy: boolean): void;
  replace(target: Addr, t: Term): void;
}

const Ctx = createContext<EditorApi | null>(null);
export const EditorProvider = Ctx.Provider;
const useEditor = () => {
  const c = useContext(Ctx);
  if (!c) throw new Error('EditorProvider missing');
  return c;
};

// -------------------------------------------------------------------- blocks

const kindClass = (t: Term) => `rm-k-${t.k}`;

function Slot({ term, addr, i }: { term: Term; addr: Addr; i: number }) {
  return <Block term={term} addr={{ ...addr, path: [...addr.path, i] }} />;
}

function Args({ args, addr }: { args: Term[]; addr: Addr }) {
  return (
    <>
      {args.map((a, i) => (
        <React.Fragment key={i}>
          {i > 0 && <span className="rm-punct">, </span>}
          <Slot term={a} addr={addr} i={i} />
        </React.Fragment>
      ))}
    </>
  );
}

function Body({ term, addr }: { term: Term; addr: Addr }) {
  switch (term.k) {
    case 'hole':
      return <span className="rm-hole-mark">?</span>;
    case 'wild':
      return <span className="rm-lit">_</span>;
    case 'var':
      return <span className="rm-lit">{term.name}</span>;
    case 'int':
      return <span className="rm-lit">{term.value}</span>;
    case 'bool':
      return <span className="rm-lit">{String(term.value)}</span>;
    case 'call':
      return (
        <>
          <span className="rm-name">{term.name}</span>
          <span className="rm-punct">(</span>
          <Args args={term.args} addr={addr} />
          <span className="rm-punct">)</span>
        </>
      );
    case 'con': {
      if (term.name === 'Nil' && term.args.length === 0) return <span className="rm-name">[]</span>;
      if (term.name === 'Cons' && term.args.length === 2)
        return (
          <>
            <Slot term={term.args[0]} addr={addr} i={0} />
            <span className="rm-punct rm-op"> :: </span>
            <Slot term={term.args[1]} addr={addr} i={1} />
          </>
        );
      if (term.name === 'Pair' && term.args.length === 2)
        return (
          <>
            <span className="rm-punct">(</span>
            <Slot term={term.args[0]} addr={addr} i={0} />
            <span className="rm-punct">, </span>
            <Slot term={term.args[1]} addr={addr} i={1} />
            <span className="rm-punct">)</span>
          </>
        );
      return (
        <>
          <span className="rm-name">{term.name}</span>
          {term.args.length > 0 && (
            <>
              <span className="rm-punct">(</span>
              <Args args={term.args} addr={addr} />
              <span className="rm-punct">)</span>
            </>
          )}
        </>
      );
    }
  }
}

export function Block({ term, addr }: { term: Term; addr: Addr }) {
  const api = useEditor();
  const [editing, setEditing] = useState(false);
  const key = addrKey(addr);
  const isHole = term.k === 'hole';
  const over = api.hover === key;

  if (editing)
    return (
      <TextEdit
        initial={isHole ? '' : printTerm(term)}
        side={sideOf(addr)}
        onCancel={() => setEditing(false)}
        onCommit={(t) => {
          setEditing(false);
          api.replace(addr, t);
        }}
      />
    );

  return (
    <span
      className={`rm-block ${kindClass(term)}${over ? ' rm-over' : ''}`}
      data-addr={key}
      draggable={!isHole}
      title={isHole ? 'Empty slot: drop a block here, click to type' : 'Drag to move/swap (Alt = copy) · double-click to edit as text'}
      onDragStart={(e) => {
        e.stopPropagation();
        api.drag.current = { from: 'slot', addr };
        e.dataTransfer.effectAllowed = 'copyMove';
        e.dataTransfer.setData('text/plain', printTerm(term));
      }}
      onDragEnd={() => {
        api.drag.current = null;
        api.setHover(null);
      }}
      onDragOver={(e) => {
        if (!api.drag.current) return;
        e.preventDefault();
        e.stopPropagation();
        e.dataTransfer.dropEffect = e.altKey ? 'copy' : 'move';
        api.setHover(key);
      }}
      onDrop={(e) => {
        e.preventDefault();
        e.stopPropagation();
        const p = api.drag.current;
        api.drag.current = null;
        api.setHover(null);
        if (p) api.drop(addr, p, e.altKey);
      }}
      onClick={(e) => {
        e.stopPropagation();
        if (api.armed) {
          api.replace(addr, JSON.parse(JSON.stringify(api.armed)));
          api.setArmed(null);
        } else if (isHole) setEditing(true);
      }}
      onDoubleClick={(e) => {
        e.stopPropagation();
        setEditing(true);
      }}
    >
      <Body term={term} addr={addr} />
      {!isHole && (
        <button
          type="button"
          className="rm-x"
          aria-label="Clear this block"
          title="Clear this block"
          onClick={(e) => {
            e.stopPropagation();
            api.replace(addr, hole());
          }}
        >
          ×
        </button>
      )}
    </span>
  );
}

/** A tiny text box that parses its content with the real parser. */
function TextEdit({
  initial, side, onCommit, onCancel,
}: {
  initial: string;
  side: 'pattern' | 'template';
  onCommit(t: Term): void;
  onCancel(): void;
}) {
  const [val, setVal] = useState(initial);
  const [err, setErr] = useState<string | null>(null);
  const ref = useRef<HTMLInputElement>(null);
  useEffect(() => {
    ref.current?.focus();
    ref.current?.select();
  }, []);
  const commit = () => {
    if (val.trim() === '') return onCancel();
    const r = parseTermText(val, side);
    if (r.ok) onCommit(r.term);
    else setErr(r.message);
  };
  return (
    <span className="rm-edit-wrap">
      <input
        ref={ref}
        className={`rm-edit${err ? ' rm-edit-bad' : ''}`}
        value={val}
        size={Math.max(4, val.length + 1)}
        spellCheck={false}
        aria-label={`Edit ${side} as text`}
        onChange={(e) => {
          setVal(e.target.value);
          setErr(null);
        }}
        onKeyDown={(e) => {
          e.stopPropagation();
          if (e.key === 'Enter') commit();
          if (e.key === 'Escape') onCancel();
        }}
        onBlur={() => (err ? onCancel() : commit())}
        onClick={(e) => e.stopPropagation()}
      />
      {err && <span className="rm-edit-err" role="alert">{err}</span>}
    </span>
  );
}

// ------------------------------------------------------------------- palette

export function Palette({
  groups, onNewConstructor,
}: {
  groups: PaletteGroup[];
  onNewConstructor(name: string, arity: number): string | null;
}) {
  const api = useEditor();
  const [name, setName] = useState('');
  const [arity, setArity] = useState(1);
  const [problem, setProblem] = useState<string | null>(null);
  return (
    <aside className="rm-palette" aria-label="Block palette">
      <h2>Blocks</h2>
      <p className="rm-muted">
        Drag a block onto a slot, or click it and then click a slot.
        Double-click any block to edit its text.
      </p>
      {api.armed && (
        <button type="button" className="rm-btn rm-armed-note" onClick={() => api.setArmed(null)}>
          Placing <code>{printTerm(api.armed)}</code> — click a slot (Esc to cancel)
        </button>
      )}
      {groups.map((g) => (
        <section key={g.title}>
          <h3>{g.title}</h3>
          <div className="rm-chips">
            {g.items.map((it, i) => (
              <PaletteChip key={i} term={it.term} hint={it.hint} />
            ))}
          </div>
        </section>
      ))}
      <section>
        <h3>New constructor</h3>
        <form
          className="rm-newcon"
          onSubmit={(e) => {
            e.preventDefault();
            const p = onNewConstructor(name.trim(), arity);
            setProblem(p);
            if (!p) setName('');
          }}
        >
          <input
            value={name}
            onChange={(e) => setName(e.target.value)}
            placeholder="Name, e.g. Frame"
            aria-label="Constructor name"
            spellCheck={false}
          />
          <input
            type="number"
            min={0}
            max={8}
            value={arity}
            onChange={(e) => setArity(Math.max(0, Math.min(8, Number(e.target.value) || 0)))}
            aria-label="Number of arguments"
            title="Number of arguments"
          />
          <button type="submit" className="rm-btn">Add</button>
        </form>
        {problem && <p className="rm-error-text">{problem}</p>}
      </section>
    </aside>
  );
}

export function PaletteChip({ term, hint }: { term: Term; hint: string }) {
  const api = useEditor();
  const armed = api.armed && JSON.stringify(api.armed) === JSON.stringify(term);
  return (
    <button
      type="button"
      className={`rm-chip ${kindClass(term)}${armed ? ' rm-chip-armed' : ''}`}
      draggable
      title={hint}
      onDragStart={(e) => {
        api.drag.current = { from: 'palette', term };
        e.dataTransfer.effectAllowed = 'copyMove';
        e.dataTransfer.setData('text/plain', printTerm(term));
      }}
      onDragEnd={() => {
        api.drag.current = null;
        api.setHover(null);
      }}
      onClick={() => api.setArmed(armed ? null : term)}
    >
      {printTerm(term)}
    </button>
  );
}

// ------------------------------------------------------------ binding lists

/** `REG = block` rows, used for init, final and both sides of a rule. */
export function Bindings({
  sec, rule, entries, registers, onAdd, onRemove, onRegister, emptyText,
}: {
  sec: BindingSection;
  rule?: number;
  entries: Binding[];
  registers: Register[];
  onAdd(register: string): void;
  onRemove(entry: number): void;
  onRegister(entry: number, register: string): void;
  emptyText?: string;
}) {
  const unused = registers.filter((r) => !entries.some((e) => e.register === r.name));
  const roleOf = (name: string): Role => registers.find((r) => r.name === name)?.role ?? 'other';
  return (
    <div className="rm-bindings">
      {entries.length === 0 && emptyText && <p className="rm-muted">{emptyText}</p>}
      {entries.map((b, i) => (
        <div className="rm-row" key={i}>
          <select
            className={`rm-regsel rm-role-${roleOf(b.register)}`}
            value={b.register}
            aria-label="Register"
            onChange={(e) => onRegister(i, e.target.value)}
            draggable={true}
          >
            {!registers.some((r) => r.name === b.register) && <option value={b.register}>{b.register} (unknown)</option>}
            {registers.map((r) => (
              <option key={r.name} value={r.name}>{r.name}</option>
            ))}
          </select>
          <span className="rm-punct">=</span>
          <Block term={b.term} addr={{ sec, rule, entry: i, path: [] }} />
          <button type="button" className="rm-icon" aria-label={`Remove ${b.register}`} title="Remove this register" onClick={() => onRemove(i)}>
            ×
          </button>
        </div>
      ))}
      {unused.length > 0 && (
        <select
          className="rm-add"
          value=""
          aria-label="Add a register here"
          onChange={(e) => e.target.value && onAdd(e.target.value)}
        >
          <option value="">+ register…</option>
          {unused.map((r) => (
            <option key={r.name} value={r.name}>{r.name}</option>
          ))}
        </select>
      )}
    </div>
  );
}

// ---------------------------------------------------------------- rule card

export function RuleCard({
  rule, index, count, registers, diags, ops,
}: {
  rule: Rule;
  index: number;
  count: number;
  registers: Register[];
  diags: Diag[];
  ops: {
    rename(name: string): void;
    move(d: -1 | 1): void;
    duplicate(): void;
    remove(): void;
    setGuard(g: Term | null): void;
    add(sec: BindingSection, reg: string): void;
    removeBinding(sec: BindingSection, entry: number): void;
    setRegister(sec: BindingSection, entry: number, reg: string): void;
  };
}) {
  const vars = useMemo(() => boundVars(rule), [rule]);
  const errors = diags.filter((d) => d.sev === 'error').length;
  const warnings = diags.length - errors;
  return (
    <article className={`rm-rule${errors ? ' rm-has-error' : warnings ? ' rm-has-warning' : ''}`}>
      <header className="rm-rule-head">
        <span className="rm-rule-no" title="Rules are tried top to bottom; the first that applies fires">{index + 1}</span>
        <label className="rm-visually-hidden" htmlFor={`rn-${index}`}>Rule name</label>
        <input
          id={`rn-${index}`}
          className="rm-rule-name"
          value={rule.name}
          spellCheck={false}
          onChange={(e) => ops.rename(e.target.value)}
        />
        <span className="rm-spacer" />
        {errors > 0 && <span className="rm-badge rm-badge-err">{errors} error{errors > 1 ? 's' : ''}</span>}
        {warnings > 0 && <span className="rm-badge rm-badge-warn">{warnings} warning{warnings > 1 ? 's' : ''}</span>}
        <button type="button" className="rm-icon" onClick={() => ops.move(-1)} disabled={index === 0} aria-label="Move rule up" title="Move up (earlier = higher priority)">↑</button>
        <button type="button" className="rm-icon" onClick={() => ops.move(1)} disabled={index === count - 1} aria-label="Move rule down" title="Move down">↓</button>
        <button type="button" className="rm-icon" onClick={ops.duplicate} aria-label="Duplicate rule" title="Duplicate">⧉</button>
        <button type="button" className="rm-icon rm-icon-danger" onClick={ops.remove} aria-label="Delete rule" title="Delete rule">🗑</button>
      </header>

      <div className="rm-rule-body">
        <div className="rm-side">
          <h4>when the machine is in state</h4>
          <Bindings
            sec="lhs" rule={index} entries={rule.lhs} registers={registers}
            onAdd={(r) => ops.add('lhs', r)} onRemove={(i) => ops.removeBinding('lhs', i)}
            onRegister={(i, r) => ops.setRegister('lhs', i, r)}
            emptyText="Pick a register to match."
          />
        </div>
        <div className="rm-arrow" aria-hidden>⇒</div>
        <div className="rm-side">
          <h4>it moves to state</h4>
          <Bindings
            sec="rhs" rule={index} entries={rule.rhs} registers={registers}
            onAdd={(r) => ops.add('rhs', r)} onRemove={(i) => ops.removeBinding('rhs', i)}
            onRegister={(i, r) => ops.setRegister('rhs', i, r)}
            emptyText="Pick a register to update."
          />
        </div>
      </div>

      <div className="rm-guard">
        {rule.guard ? (
          <>
            <span className="rm-kw">when</span>
            <Block term={rule.guard} addr={{ sec: 'guard', rule: index, path: [] }} />
            <button type="button" className="rm-icon" aria-label="Remove guard" title="Remove guard" onClick={() => ops.setGuard(null)}>×</button>
          </>
        ) : (
          <button type="button" className="rm-btn rm-btn-ghost" onClick={() => ops.setGuard(hole())}>+ guard (when …)</button>
        )}
        {vars.length > 0 && (
          <span className="rm-vars" title="Variables bound on the left. Drag one into the right side.">
            <span className="rm-muted">bound:</span>
            {vars.map((x) => (
              <PaletteChip key={x} term={{ k: 'var', name: x }} hint={`variable ${x}, bound on the left`} />
            ))}
          </span>
        )}
      </div>

      {diags.length > 0 && (
        <ul className="rm-diags">
          {diags.map((d, i) => (
            <li key={i} className={`rm-diag rm-diag-${d.sev}`}>{d.msg}</li>
          ))}
        </ul>
      )}
    </article>
  );
}

// ---------------------------------------------------------- components panel

export function RegisterCard({
  reg, onRename, onRole, onRemove, problem,
}: {
  reg: Register;
  onRename(name: string): void;
  onRole(role: Role): void;
  onRemove(): void;
  problem(name: string): string | null;
}) {
  const [draft, setDraft] = useState(reg.name);
  const [err, setErr] = useState<string | null>(null);
  useEffect(() => setDraft(reg.name), [reg.name]);
  const commit = () => {
    if (draft === reg.name) return setErr(null);
    const p = problem(draft);
    if (p) {
      setErr(p);
      setDraft(reg.name);
    } else {
      setErr(null);
      onRename(draft);
    }
  };
  return (
    <div className={`rm-reg rm-role-${reg.role}`}>
      <input
        className="rm-reg-name"
        value={draft}
        aria-label="Register name"
        spellCheck={false}
        onChange={(e) => setDraft(e.target.value)}
        onBlur={commit}
        onKeyDown={(e) => e.key === 'Enter' && (e.target as HTMLInputElement).blur()}
      />
      <select value={reg.role} aria-label="Component type" onChange={(e) => onRole(e.target.value as Role)}>
        {COMPONENTS.map((c) => (
          <option key={c.role} value={c.role}>{c.label}</option>
        ))}
      </select>
      <button type="button" className="rm-icon rm-icon-danger" aria-label={`Remove register ${reg.name}`} title="Remove (also removes it from every rule)" onClick={onRemove}>×</button>
      {err && <span className="rm-error-text">{err}</span>}
    </div>
  );
}

export type { Machine };
