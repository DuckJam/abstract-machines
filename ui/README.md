# Abstract machine editor

The React UI mounts `RuleMachinePage`, which lets you edit a rule-defined
machine in blocks or as rule-language text. Its **Run with the OCaml
interpreter** panel runs the current definition and program in the compiled
OCaml interpreter, with optional step tracing and a configurable fuel limit.

## Run locally

From this directory:

```sh
npm install
npm run dev
```

The `dev` and `build` scripts compile the OCaml APIs with Dune before starting
Vite or creating the production build. Dune and the OCaml project dependencies
must be installed.
