import type { Session, View } from '../machines';

export type RuleRunResult =
  | { ok: true; output: string }
  | { ok: false; error: string };

export type RuleSessionResult =
  | { ok: true; session: Session }
  | { ok: false; error: string };

interface RawRuleSession {
  step(): string;
  back(): string;
  run(): string;
  reset(): string;
  view(): string;
}

interface RawCreateResult {
  session(): RawRuleSession | null;
  error(): string | null;
}

interface RawRuleApi {
  create(machine: string, program: string): RawCreateResult;
  run(machine: string, program: string, trace: boolean, fuel: number): string;
}

declare global {
  interface Window {
    abstractRuleMachines?: RawRuleApi;
  }
}

let loading: Promise<RawRuleApi> | undefined;

function loadRuntime(): Promise<RawRuleApi> {
  loading ??= new Promise<RawRuleApi>((resolve, reject) => {
    const script = document.createElement('script');
    script.src = `${import.meta.env.BASE_URL}rule-machines.js`;
    script.onload = () => {
      if (window.abstractRuleMachines) resolve(window.abstractRuleMachines);
      else reject(new Error('rule-machines.js loaded but exported no API'));
    };
    script.onerror = () => reject(new Error('Could not load rule-machines.js'));
    document.head.appendChild(script);
  });
  return loading;
}

function decodeResult(json: string): RuleRunResult {
  const result: unknown = JSON.parse(json);
  if (
    typeof result === 'object' &&
    result !== null &&
    'ok' in result &&
    result.ok === true &&
    'output' in result &&
    typeof result.output === 'string'
  ) {
    return { ok: true, output: result.output };
  }
  if (
    typeof result === 'object' &&
    result !== null &&
    'ok' in result &&
    result.ok === false &&
    'error' in result &&
    typeof result.error === 'string'
  ) {
    return { ok: false, error: result.error };
  }
  throw new Error('OCaml rule runtime returned an invalid response');
}

function decodeView(json: string): View {
  const result: unknown = JSON.parse(json);
  if (
    typeof result !== 'object' ||
    result === null ||
    !('registers' in result) ||
    !Array.isArray(result.registers) ||
    !result.registers.every(
      (register: unknown) =>
        typeof register === 'object' &&
        register !== null &&
        'name' in register &&
        typeof register.name === 'string' &&
        'items' in register &&
        Array.isArray(register.items) &&
        register.items.every((item: unknown) => typeof item === 'string'),
    ) ||
    !('final' in result) ||
    typeof result.final !== 'boolean' ||
    !('error' in result) ||
    !(result.error === null || typeof result.error === 'string') ||
    !('steps' in result) ||
    typeof result.steps !== 'number' ||
    !Number.isInteger(result.steps)
  ) {
    throw new Error('OCaml rule runtime returned an invalid session view');
  }
  return result as View;
}

const wrapSession = (raw: RawRuleSession): Session => ({
  step: () => decodeView(raw.step()),
  back: () => decodeView(raw.back()),
  run: () => decodeView(raw.run()),
  reset: () => decodeView(raw.reset()),
  view: () => decodeView(raw.view()),
});

export async function createRuleSession(
  machine: string,
  program: string,
): Promise<RuleSessionResult> {
  const api = await loadRuntime();
  const result = api.create(machine, program);
  const error = result.error();
  if (error !== null) return { ok: false, error };
  const session = result.session();
  if (session === null) throw new Error('OCaml rule runtime returned no session');
  return { ok: true, session: wrapSession(session) };
}

export async function runRuleMachine(
  machine: string,
  program: string,
  trace: boolean,
  fuel: number,
): Promise<RuleRunResult> {
  const api = await loadRuntime();
  return decodeResult(api.run(machine, program, trace, fuel));
}
