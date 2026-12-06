import { useCallback, useEffect, useRef, useState } from "react";
import { loadMachines, type Api, type Session, type View } from "./machines";
import { createRuleSession } from "./rule-machine-editor/runtime";
import {
  localStorageStore,
  MACHINE_LIBRARY_EVENT,
} from "./rule-machine-editor/store";

const BUILTIN_PREFIX = "builtin:";
const RULE_PREFIX = "rule:";

export default function App() {
  const [api, setApi] = useState<Api>();
  const [apiError, setApiError] = useState<string | null>(null);
  const [machine, setMachine] = useState("");
  const [savedRules, setSavedRules] = useState<string[]>([]);
  const [libraryVersion, setLibraryVersion] = useState(0);
  const [source, setSource] = useState("if 3 < 0 then (fun x -> x + 1) 2 else (fun x -> fun y -> y*x) 10 3");
  const [error, setError] = useState<string | null>(null);
  const [view, setView] = useState<View>();
  const [prev, setPrev] = useState<View>();
  const session = useRef<Session | null>(null);
  const loadRequest = useRef(0);
  const sourceRef = useRef(source);

  useEffect(() => {
    loadMachines()
      .then((loaded) => {
        setApi(loaded);
        if (loaded.machines.length > 0) {
          setMachine(`${BUILTIN_PREFIX}${loaded.machines[0]}`);
        }
      })
      .catch((reason: unknown) => {
        setApiError(reason instanceof Error ? reason.message : String(reason));
      });
  }, []);

  useEffect(() => {
    let active = true;
    const refresh = async () => {
      const names = await localStorageStore.list();
      if (active) {
        setSavedRules(names);
        setLibraryVersion((version) => version + 1);
      }
    };
    const onStorage = (event: StorageEvent) => {
      if (
        event.key === null ||
        event.key.startsWith("abstract-machine-rules:")
      ) {
        void refresh();
      }
    };
    void refresh();
    window.addEventListener(MACHINE_LIBRARY_EVENT, refresh);
    window.addEventListener("storage", onStorage);
    return () => {
      active = false;
      window.removeEventListener(MACHINE_LIBRARY_EVENT, refresh);
      window.removeEventListener("storage", onStorage);
    };
  }, []);

  const loadSelected = useCallback(async (programSource: string) => {
    const request = ++loadRequest.current;
    session.current = null;
    setError(null);
    setPrev(undefined);
    setView(undefined);
    if (!api || !machine) return;

    if (machine.startsWith(BUILTIN_PREFIX)) {
      const machineName = machine.slice(BUILTIN_PREFIX.length);
      const parsed = api.parse(programSource);
      if (!parsed.ok) {
        setError(`Program parse error: ${parsed.error}`);
        return;
      }
      const created = api.create(machineName, programSource);
      if (!created) {
        setError(`Could not create a session for ${machineName}.`);
        return;
      }
      session.current = created;
      setView(created.view());
      return;
    }

    if (machine.startsWith(RULE_PREFIX)) {
      const name = machine.slice(RULE_PREFIX.length);
      try {
        const file = await localStorageStore.load(name);
        if (request !== loadRequest.current) return;
        if (!file || typeof file.source !== "string") {
          setError(`Could not load the saved rule machine "${name}".`);
          return;
        }
        const result = await createRuleSession(file.source, programSource);
        if (request !== loadRequest.current) return;
        if (!result.ok) {
          setError(result.error);
          return;
        }
        session.current = result.session;
        setView(result.session.view());
      } catch (reason) {
        if (request === loadRequest.current) {
          setError(reason instanceof Error ? reason.message : String(reason));
        }
      }
      return;
    }

    setError("Select a machine before loading a program.");
  }, [api, machine]);

  useEffect(() => {
    void loadSelected(sourceRef.current);
  }, [loadSelected, libraryVersion]);

  const show = (next: View) => {
    setPrev(view);
    setView(next);
  };
  const load = () => void loadSelected(source);
  const act = (action: (active: Session) => View) => {
    if (session.current) show(action(session.current));
  };
  const changed = (name: string, items: string[]) =>
    prev !== undefined &&
    JSON.stringify(prev.registers.find((register) => register.name === name)?.items) !==
      JSON.stringify(items);

  if (apiError) return <p className="error" role="alert">Could not load machines: {apiError}</p>;
  if (!api) return <p>Loading…</p>;
  return (
    <main className="app">
      <h1>Abstract machines</h1>

      <div className="toolbar">
        <label>
          Machine
          <select value={machine} onChange={(event) => setMachine(event.target.value)}>
            <optgroup label="Built-in machines">
              {api.machines.map((name) => (
                <option key={name} value={`${BUILTIN_PREFIX}${name}`}>{name}</option>
              ))}
            </optgroup>
            {savedRules.length > 0 && (
              <optgroup label="Saved rule machines">
                {savedRules.map((name) => (
                  <option key={name} value={`${RULE_PREFIX}${name}`}>{name}</option>
                ))}
              </optgroup>
            )}
          </select>
        </label>
      </div>

      <div className="editor">
        <textarea
          value={source}
          spellCheck={false}
          onChange={(event) => {
            sourceRef.current = event.target.value;
            setSource(event.target.value);
          }}
          onKeyDown={(event) => {
            if (event.ctrlKey && event.key === "Enter") load();
          }}
        />
        <button className="primary" onClick={load}>Load</button>
      </div>
      {error && <p className="error" role="alert">{error}</p>}

      <div className="controls">
        <button onClick={() => act((active) => active.back())}>Back</button>
        <button onClick={() => act((active) => active.step())} disabled={view?.final}>Step</button>
        <button onClick={() => act((active) => active.run())} disabled={view?.final}>Run</button>
        <button onClick={() => act((active) => active.reset())}>Reset</button>
        {view && (
          <span className="status">
            Step {view.steps}
            {view.final && <b className="final"> final</b>}
          </span>
        )}
      </div>
      {view?.error && <p className="error" role="alert">Machine error: {view.error}</p>}

      {view && (
        <div className="registers">
          {view.registers.map((register) => (
            <section
              key={`${register.name}-${view.steps}`}
              className={`register${changed(register.name, register.items) ? " changed" : ""}`}
              data-register={register.name}
            >
              <h3>{register.name}</h3>
              <ul>
                {register.items.map((item, index) => (
                  <li key={index}><code>{item}</code></li>
                ))}
              </ul>
            </section>
          ))}
        </div>
      )}
    </main>
  );
}
