export type RuleRunResult =
  | { ok: true; output: string }
  | { ok: false; error: string };

interface RawRuleApi {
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

export async function runRuleMachine(
  machine: string,
  program: string,
  trace: boolean,
  fuel: number,
): Promise<RuleRunResult> {
  const api = await loadRuntime();
  return decodeResult(api.run(machine, program, trace, fuel));
}
