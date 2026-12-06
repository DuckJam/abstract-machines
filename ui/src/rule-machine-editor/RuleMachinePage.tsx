/**
 * Abstract-machine rule editor page.
 *
 *   <RuleMachinePage />                          // uses localStorage for the "library"
 *   <RuleMachinePage store={myApiStore} />       // or plug in your own storage (see store.ts)
 *
 * Two ways to author the same machine, switchable at any time:
 *   Blocks  - scratch-style editor (BlockEditor.tsx)
 *   Text    - free text in the rule language itself (parser.ts / printer.ts)
 *
 * Machines are saved as JSON (model.ts: MachineFile), which also embeds the
 * rule-language source used by the compiled OCaml interpreter.
 */

import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import './RuleMachinePage.css';
import { BUILTIN_CONS, fromFile, isConName, toFile } from './model';
import type { Machine, Pos, Term } from './model';
import { parseMachine } from './parser';
import { printMachine } from './printer';
import { hasErrors, validate } from './validate';
import type { Diag } from './validate';
import { COMPONENTS, PRESETS } from './presets';
import {
  addComponent, addBinding, addRule, applyDrop, duplicateRule,
  mergeRoles, moveRule, paletteGroups, registerNameProblem, removeBinding, removeRegister,
  removeRule, renameRegister, renameRule, setBindingRegister, setGuard, setRegisterRole,
  setTerm, stripPos,
} from './ops';
import type { Addr, BindingSection, Payload } from './ops';
import {
  Bindings, EditorProvider, Palette, RegisterCard, RuleCard,
} from './BlockEditor';
import type { EditorApi } from './BlockEditor';
import { downloadText, localStorageStore, safeFileName } from './store';
import type { MachineStore } from './store';
import { runRuleMachine } from './runtime';
import SyntaxHighlightedTextarea from './SyntaxHighlightedTextarea';
import type { TextMarker } from './SyntaxHighlightedTextarea';

// NB: must not start with the library prefix in store.ts ("abstract-machine-rules:")
const DRAFT_KEY = 'abstract-machine-rules-draft';

interface Hist {
  past: Machine[];
  present: Machine;
  future: Machine[];
}

type Notice = { kind: 'ok' | 'err'; text: string } | null;

function loadDraft(): Machine | null {
  try {
    const raw = localStorage.getItem(DRAFT_KEY);
    return raw ? fromFile(JSON.parse(raw)).machine : null;
  } catch {
    return null;
  }
}

export interface RuleMachinePageProps {
  store?: MachineStore;
  /** Machine to start from; defaults to the last autosaved draft, else the CEK example. */
  initial?: Machine;
}

export default function RuleMachinePage({ store = localStorageStore, initial }: RuleMachinePageProps) {
  // ------------------------------------------------------------- state
  const [hist, setHist] = useState<Hist>(() => ({
    past: [],
    present: initial ?? loadDraft() ?? PRESETS.find((p) => p.id === 'cek')!.make(),
    future: [],
  }));
  const machine = hist.present;

  /** Record an undoable edit. Block edits drop stale text positions. */
  const commit = useCallback((f: (m: Machine) => Machine) => {
    setHist((h) => {
      const next = f(h.present);
      if (next === h.present) return h;
      return { past: [...h.past.slice(-99), h.present], present: stripPos(next), future: [] };
    });
  }, []);
  /** Replace without recording (used for every keystroke in the text editor). */
  const silent = useCallback((m: Machine) => setHist((h) => ({ ...h, present: m })), []);
  const undo = useCallback(
    () => setHist((h) => (h.past.length ? { past: h.past.slice(0, -1), present: h.past[h.past.length - 1], future: [h.present, ...h.future] } : h)),
    [],
  );
  const redo = useCallback(
    () => setHist((h) => (h.future.length ? { past: [...h.past, h.present], present: h.future[0], future: h.future.slice(1) } : h)),
    [],
  );

  const [mode, setMode] = useState<'blocks' | 'text'>('blocks');
  const [text, setText] = useState('');
  const [parseErr, setParseErr] = useState<{ pos: Pos; message: string } | null>(null);
  const [armed, setArmed] = useState<Term | null>(null);
  const [hover, setHover] = useState<string | null>(null);
  const [extraCons, setExtraCons] = useState<Record<string, number>>({});
  const [notice, setNotice] = useState<Notice>(null);
  const [saved, setSaved] = useState<string[]>([]);
  const [program, setProgram] = useState('(fun x -> fun y -> y*x) 10 3');
  const [trace, setTrace] = useState(true);
  const [fuel, setFuel] = useState('100000');
  const [runOutput, setRunOutput] = useState<string | null>(null);
  const [runError, setRunError] = useState<string | null>(null);
  const [running, setRunning] = useState(false);
  const drag = useRef<Payload | null>(null);
  const fileInput = useRef<HTMLInputElement>(null);

  const diags = useMemo(() => validate(machine), [machine]);
  const errorCount = diags.filter((d) => d.sev === 'error').length;
  const warnCount = diags.length - errorCount;
  const textMarkers = useMemo<TextMarker[]>(
    () => parseErr
      ? [{ pos: parseErr.pos, severity: 'error' }]
      : diags.flatMap((diag) => diag.pos
        ? [{ pos: diag.pos, severity: diag.sev }]
        : []),
    [parseErr, diags],
  );

  const flash = (kind: 'ok' | 'err', text: string) => setNotice({ kind, text });

  // ------------------------------------------------------- persistence
  useEffect(() => {
    try {
      localStorage.setItem(DRAFT_KEY, JSON.stringify(toFile(machine, '')));
    } catch {
      /* private mode etc: autosave is a convenience only */
    }
  }, [machine]);

  const refreshLibrary = useCallback(() => store.list().then(setSaved).catch(() => setSaved([])), [store]);
  useEffect(() => {
    refreshLibrary();
  }, [refreshLibrary]);

  const source = () => printMachine(machine);
  const run = async () => {
    const stepLimit = Number(fuel);
    if (!Number.isSafeInteger(stepLimit) || stepLimit < 0) {
      setRunError('Step limit must be a non-negative integer.');
      setRunOutput(null);
      return;
    }

    setRunning(true);
    setRunError(null);
    setRunOutput(null);
    try {
      const result = await runRuleMachine(
        mode === 'text' ? text : source(),
        program,
        trace,
        stepLimit,
      );
      if (result.ok) setRunOutput(result.output);
      else setRunError(result.error);
    } catch (e) {
      const message = e instanceof Error ? e.message : String(e);
      setRunError(`Could not run the machine: ${message}`);
    } finally {
      setRunning(false);
    }
  };

  const saveJSON = () => {
    downloadText(`${safeFileName(machine.name)}.machine.json`, JSON.stringify(toFile(machine, source()), null, 2));
    flash('ok', `Downloaded ${safeFileName(machine.name)}.machine.json`);
  };
  const exportRl = () => {
    downloadText(`${safeFileName(machine.name)}.rl`, source(), 'text/plain');
    flash('ok', `Downloaded ${safeFileName(machine.name)}.rl`);
  };
  const saveToLibrary = async () => {
    try {
      await store.save(machine.name, toFile(machine, source()));
      await refreshLibrary();
      flash('ok', `Saved “${machine.name}” to the library.`);
    } catch (e) {
      flash('err', `Could not save: ${(e as Error).message}`);
    }
  };

  /** Load a machine from JSON or rule-language text. Undoable. */
  const loadFromText = (raw: string, label: string) => {
    try {
      let next: Machine;
      if (raw.trimStart().startsWith('{')) {
        const { machine: m, source: src } = fromFile(JSON.parse(raw));
        next = m;
        void src;
      } else {
        const r = parseMachine(raw);
        if (!r.ok) throw new Error(`line ${r.error.pos.line}, col ${r.error.pos.col}: ${r.error.message}`);
        next = r.machine;
      }
      if (mode === 'text') {
        setText(printMachine(next));
        setParseErr(null);
      }
      commit(() => next);
      flash('ok', `Opened ${label}.`);
    } catch (e) {
      flash('err', `Could not open ${label}: ${(e as Error).message}`);
    }
  };
  const openFile = async (f: File) => loadFromText(await f.text(), f.name);
  const openFromLibrary = async (name: string) => {
    const f = await store.load(name);
    if (!f) return flash('err', `“${name}” was not found in the library.`);
    loadFromText(JSON.stringify(f), `“${name}”`);
  };

  // ----------------------------------------------------- text <-> blocks
  const enterText = () => {
    const printed = printMachine(machine);
    setHist((h) => ({ past: [...h.past.slice(-99), h.present], present: h.present, future: [] })); // one undo step for the whole text session
    const r = parseMachine(printed);
    if (r.ok) {
      silent(mergeRoles(r.machine, machine)); // attaches line numbers to diagnostics
      setParseErr(null);
    } else setParseErr(r.error);
    setText(printed);
    setMode('text');
  };
  const leaveText = () => {
    if (parseErr) return;
    silent(stripPos(machine));
    setMode('blocks');
  };
  const onText = (t: string) => {
    setText(t);
    const r = parseMachine(t);
    if (r.ok) {
      silent(mergeRoles(r.machine, machine));
      setParseErr(null);
    } else setParseErr(r.error);
  };

  // ---------------------------------------------------------- keyboard
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (e.key === 'Escape') setArmed(null);
      const el = e.target as HTMLElement;
      if (mode !== 'blocks' || /^(INPUT|TEXTAREA|SELECT)$/.test(el.tagName)) return;
      if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'z') {
        e.preventDefault();
        e.shiftKey ? redo() : undo();
      } else if ((e.metaKey || e.ctrlKey) && e.key.toLowerCase() === 'y') {
        e.preventDefault();
        redo();
      }
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [mode, undo, redo]);

  // ----------------------------------------------------- editor plumbing
  const api: EditorApi = useMemo(
    () => ({
      drag,
      hover,
      setHover,
      armed,
      setArmed,
      drop(target: Addr, p: Payload, copy: boolean) {
        const next = applyDrop(machine, p, target, copy);
        if (next === null) flash('err', 'A block can’t be dropped inside itself.');
        else commit(() => next);
      },
      replace(target: Addr, t: Term) {
        commit((m) => setTerm(m, target, t));
      },
    }),
    [machine, hover, armed, commit],
  );

  const groups = useMemo(() => paletteGroups(machine, extraCons), [machine, extraCons]);
  const addConstructor = (name: string, arity: number): string | null => {
    if (!isConName(name)) return 'Constructor names start with a capital letter, e.g. Frame.';
    if (name in BUILTIN_CONS) return `${name} is already built in.`;
    setExtraCons((x) => ({ ...x, [name]: arity }));
    return null;
  };

  const sectionDiags = (section: Diag['where']['section']) =>
    diags.filter((d) => d.where.section === section);
  const ruleDiags = (name: string) => diags.filter((d) => d.where.section === 'rule' && d.where.rule === name);

  const DiagList = ({ items }: { items: Diag[] }) =>
    items.length === 0 ? null : (
      <ul className="rm-diags">
        {items.map((d, i) => (
          <li key={i} className={`rm-diag rm-diag-${d.sev}`}>{d.msg}</li>
        ))}
      </ul>
    );

  const bindingOps = (sec: BindingSection, rule?: number) => ({
    onAdd: (r: string) => commit((m) => addBinding(m, sec, rule, r)),
    onRemove: (i: number) => commit((m) => removeBinding(m, sec, rule, i)),
    onRegister: (i: number, r: string) => commit((m) => setBindingRegister(m, sec, rule, i, r)),
  });

  // ------------------------------------------------------------ render
  return (
    <div className={`rm-page${armed ? ' rm-is-armed' : ''}`} onDragOver={() => hover && setHover(null)}>
      <header className="rm-top">
        <div className="rm-title">
          <h1>Abstract machine rules</h1>
          <label className="rm-visually-hidden" htmlFor="rm-name">Machine name</label>
          <input
            id="rm-name"
            className="rm-machine-name"
            value={machine.name}
            spellCheck={false}
            onChange={(e) => commit((m) => ({ ...m, name: e.target.value }))}
            disabled={mode === 'text'}
            title={mode === 'text' ? 'Edit the name in the text' : 'Machine name'}
          />
        </div>

        <div className="rm-tabs" role="tablist" aria-label="Editor mode">
          <button type="button" role="tab" aria-selected={mode === 'blocks'} className={mode === 'blocks' ? 'on' : ''}
            onClick={leaveText} disabled={mode === 'text' && !!parseErr}
            title={mode === 'text' && parseErr ? 'Fix the syntax error to switch back' : ''}>
            Blocks
          </button>
          <button type="button" role="tab" aria-selected={mode === 'text'} className={mode === 'text' ? 'on' : ''} onClick={mode === 'text' ? undefined : enterText}>
            Text
          </button>
        </div>

        <div className="rm-actions">
          <select value="" aria-label="Start from an example" onChange={(e) => {
            const p = PRESETS.find((x) => x.id === e.target.value);
            if (p) {
              const m = p.make();
              if (mode === 'text') { setText(printMachine(m)); setParseErr(null); }
              commit(() => m);
            }
          }}>
            <option value="">New from…</option>
            {PRESETS.map((p) => <option key={p.id} value={p.id}>{p.label}</option>)}
          </select>
          <button type="button" className="rm-btn" onClick={undo} disabled={!hist.past.length} title="Undo (Ctrl/⌘ Z)">↶ Undo</button>
          <button type="button" className="rm-btn" onClick={redo} disabled={!hist.future.length} title="Redo (Ctrl/⌘ Shift Z)">↷ Redo</button>
          <span className="rm-sep" />
          <button type="button" className="rm-btn rm-btn-primary" onClick={saveJSON} title="Download as a .json file">Save JSON</button>
          <button type="button" className="rm-btn" onClick={() => fileInput.current?.click()}>Open…</button>
          <input ref={fileInput} type="file" accept=".json,.rl,.txt,application/json,text/plain" hidden
            onChange={(e) => { const f = e.target.files?.[0]; if (f) void openFile(f); e.target.value = ''; }} />
          <button type="button" className="rm-btn" onClick={exportRl} title="Download as rule-language text (.rl)">Export .rl</button>
          <span className="rm-sep" />
          <button type="button" className="rm-btn" onClick={() => void saveToLibrary()} title="Keep a copy in the in-app library">Save to library</button>
          <select value="" aria-label="Open from library" disabled={!saved.length} onChange={(e) => e.target.value && void openFromLibrary(e.target.value)}>
            <option value="">{saved.length ? 'Library…' : 'Library (empty)'}</option>
            {saved.map((n) => <option key={n} value={n}>{n}</option>)}
          </select>
        </div>
      </header>

      {notice && (
        <div className={`rm-notice rm-notice-${notice.kind}`} role="status">
          <span>{notice.text}</span>
          <button type="button" className="rm-icon" aria-label="Dismiss" onClick={() => setNotice(null)}>×</button>
        </div>
      )}

      <div className={`rm-status ${errorCount ? 'bad' : warnCount ? 'warn' : 'good'}`} role="status">
        {errorCount === 0 && warnCount === 0 && 'No problems found.'}
        {errorCount > 0 && `${errorCount} error${errorCount > 1 ? 's' : ''}`}
        {errorCount > 0 && warnCount > 0 && ' · '}
        {warnCount > 0 && `${warnCount} warning${warnCount > 1 ? 's' : ''}`}
        {hasErrors(diags) && ' — the machine can still be saved, but it will not run until errors are fixed.'}
      </div>

      {mode === 'blocks' ? (
        <EditorProvider value={api}>
          <div className="rm-main">
            <Palette groups={groups} onNewConstructor={addConstructor} />
            <main className="rm-canvas">
              <section className="rm-section">
                <h2>Machine components</h2>
                <p className="rm-muted">
                  A machine is assembled from registers, each holding one piece of machine state.
                  Add the components you need, then describe how they change in the rules below.
                </p>
                <div className="rm-regs">
                  {machine.registers.map((r) => (
                    <RegisterCard
                      key={r.name}
                      reg={r}
                      problem={(n) => registerNameProblem(machine, r.name, n)}
                      onRename={(n) => commit((m) => renameRegister(m, r.name, n))}
                      onRole={(role) => commit((m) => setRegisterRole(m, r.name, role))}
                      onRemove={() => commit((m) => removeRegister(m, r.name))}
                    />
                  ))}
                </div>
                <div className="rm-addcomp">
                  {COMPONENTS.map((c) => (
                    <button key={c.role} type="button" className={`rm-btn rm-role-${c.role}`} title={c.blurb}
                      onClick={() => commit((m) => addComponent(m, c.role))}>
                      + {c.label}
                    </button>
                  ))}
                </div>
                <DiagList items={[...sectionDiags('machine'), ...sectionDiags('registers')]} />
              </section>

              <section className="rm-section">
                <h2>Initial state <code>init</code></h2>
                <p className="rm-muted">What each register holds at the start. <code>$prog</code> is the program being run.</p>
                <Bindings sec="init" entries={machine.init} registers={machine.registers} {...bindingOps('init')} />
                <DiagList items={sectionDiags('init')} />
              </section>

              <section className="rm-section">
                <h2>Final state <code>final</code> <span className="rm-muted">(optional)</span></h2>
                <p className="rm-muted">Patterns that say when the machine has finished.</p>
                <Bindings sec="final" entries={machine.final} registers={machine.registers} {...bindingOps('final')}
                  emptyText="No final state: the machine only stops when no rule applies." />
                <DiagList items={sectionDiags('final')} />
              </section>

              <section className="rm-section">
                <h2>Rules</h2>
                <p className="rm-muted">Tried top to bottom. The first rule that matches fires, so order matters.</p>
                {machine.rules.map((r, i) => (
                  <RuleCard
                    key={i}
                    rule={r}
                    index={i}
                    count={machine.rules.length}
                    registers={machine.registers}
                    diags={ruleDiags(r.name)}
                    ops={{
                      rename: (n) => commit((m) => renameRule(m, i, n)),
                      move: (d) => commit((m) => moveRule(m, i, d)),
                      duplicate: () => commit((m) => duplicateRule(m, i)),
                      remove: () => commit((m) => removeRule(m, i)),
                      setGuard: (g) => commit((m) => setGuard(m, i, g)),
                      add: (sec, reg) => commit((m) => addBinding(m, sec, i, reg)),
                      removeBinding: (sec, e) => commit((m) => removeBinding(m, sec, i, e)),
                      setRegister: (sec, e, reg) => commit((m) => setBindingRegister(m, sec, i, e, reg)),
                    }}
                  />
                ))}
                <button type="button" className="rm-btn rm-btn-primary" onClick={() => commit(addRule)}>+ Add rule</button>
              </section>
            </main>
          </div>
        </EditorProvider>
      ) : (
        <div className="rm-textmode">
          <div className="rm-text-col">
            <label htmlFor="rm-text" className="rm-visually-hidden">Machine definition in the rule language</label>
            <SyntaxHighlightedTextarea
              id="rm-text"
              value={text}
              markers={textMarkers}
              onChange={onText}
            />
            {parseErr ? (
              <p id="rm-text-error" className="rm-parse-err" role="alert">
                Syntax error at line {parseErr.pos.line}, column {parseErr.pos.col}: {parseErr.message}
              </p>
            ) : (
              <p className="rm-parse-ok">Parsed successfully — switch to Blocks to edit visually.</p>
            )}
            {!parseErr && (
              <ul className="rm-diags">
                {diags.map((d, i) => (
                  <li key={i} className={`rm-diag rm-diag-${d.sev}`}>
                    {d.pos && <span className="rm-lineref">line {d.pos.line}</span>} {d.msg}
                  </li>
                ))}
              </ul>
            )}
          </div>
          <Reference />
        </div>
      )}

      <section className="rm-runner">
        <h2>Run with the OCaml interpreter</h2>
        <p className="rm-muted">
          The current machine definition and program are evaluated by the compiled OCaml rule interpreter.
        </p>
        <label className="rm-run-program">
          Program expression
          <textarea
            value={program}
            spellCheck={false}
            rows={3}
            onChange={(e) => setProgram(e.target.value)}
          />
        </label>
        <div className="rm-run-options">
          <label>
            <input type="checkbox" checked={trace} onChange={(e) => setTrace(e.target.checked)} />
            Show each step
          </label>
          <label>
            Step limit
            <input
              type="number"
              min="0"
              step="1"
              value={fuel}
              onChange={(e) => setFuel(e.target.value)}
            />
          </label>
          <button
            type="button"
            className="rm-btn rm-btn-primary"
            onClick={() => void run()}
            disabled={running || !!parseErr || hasErrors(diags)}
            title={hasErrors(diags) ? 'Fix machine errors before running' : ''}
          >
            {running ? 'Running…' : 'Run machine'}
          </button>
        </div>
        {runError && <p className="rm-parse-err" role="alert">{runError}</p>}
        {runOutput !== null && <pre className="rm-run-output">{runOutput}</pre>}
      </section>
    </div>
  );
}

function Reference() {
  return (
    <aside className="rm-ref">
      <h2>Language reference</h2>
      <pre>{`machine NAME
registers A, B, C
init A = term, B = term
final A = pattern, ...        # optional
rule NAME: A = pattern, ...
        => A = term, ...
        when term             # optional guard`}</pre>
      <h3>Terms</h3>
      <dl>
        <dt><code>42</code> <code>-1</code></dt><dd>integer</dd>
        <dt><code>x</code></dt><dd>variable: binds on the left, reads on the right</dd>
        <dt><code>_</code></dt><dd>wildcard (left side only)</dd>
        <dt><code>$prog</code></dt><dd>the program (init only)</dd>
        <dt><code>Con</code> <code>Con(t, …)</code></dt><dd>constructor (capitalised)</dd>
        <dt><code>[a, b]</code> <code>[]</code> <code>h :: t</code></dt><dd>lists</dd>
        <dt><code>(a, b)</code></dt><dd>pair</dd>
        <dt><code>prim(t, …)</code></dt><dd>primitive call (right side and guards only)</dd>
      </dl>
      <h3>Primitives</h3>
      <p><code>lookup(key, env)</code> <code>binop(op, a, b)</code> <code>if(b, ethen, eelse)</code> <code>add</code> <code>sub</code> <code>mul</code> <code>lt</code> <code>eq</code></p>
      <h3>Program encoding</h3>
      <p><code>Lit(n)</code> <code>Bool(b)</code> <code>Var(x)</code> <code>Abs(x, body)</code> <code>App(f, a)</code> <code>BinOp(op, l, r)</code>, with <code>Add Sub Mul Lt</code></p>
      <h3>Good to know</h3>
      <ul>
        <li>All right-hand sides read the <em>old</em> state: updates are simultaneous.</li>
        <li>A register not mentioned on the right keeps its value.</li>
        <li><code>#</code> starts a comment.</li>
        <li><code>?</code> marks an empty slot from the block editor.</li>
      </ul>
    </aside>
  );
}
