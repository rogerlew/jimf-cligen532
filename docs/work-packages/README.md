# Work Packages

This directory holds bounded, reproducible CLIGEN investigations and behavior
changes that may span more than one working session or require execution on a
specific development host.

## When to create one

Use a work package when work:

- may change generated climate values or reproducibility;
- requires retained before/after fixtures or statistical evidence;
- must be executed on Forest or another named environment; or
- needs a durable handoff between investigation, implementation, and review.

Small documentation corrections and routine build maintenance do not require a
package.

## Naming and layout

Name packages `YYYYMMDD-short-description`, using the date work was scoped.
The minimal layout is:

```text
YYYYMMDD-short-description/
├── package.md
└── execute_prompt.md
```

Historical packages may use `README.md` as their package brief. Add
`validation.md`, `reproduction.md`, or an `artifacts/` directory only when the
work produces evidence worth retaining. A separate tracker is not required;
record status, decisions, results, and closure in `package.md`.

## Required package content

Each package must state:

- status, scope, and target execution environment;
- the observed behavior and the question or defect under investigation;
- included and excluded work;
- safety constraints and stop conditions;
- exact acceptance criteria;
- validation commands or evidence requirements; and
- compatibility and reproducibility risks.

An `execute_prompt.md` must be self-contained enough for a new agent or
developer to run without reconstructing the investigation from chat history.

## Execution and evidence

1. Establish a clean baseline from a named Git revision before editing source.
2. Use disposable directories for generated climates and never overwrite
   retained fixtures or operational data.
3. Preserve exact commands, binary identity, input identity, exit status, and
   semantic output comparisons.
4. Test optimized and diagnostic/backtrace builds when both are supported.
5. For RNG changes, distinguish reproducibility, sequence selection, marginal
   distribution, and cross-run correlation. A byte difference alone is not a
   scientific validation.
6. Do not publish binaries, create releases, update downstream vendored copies,
   or deploy changes unless the package explicitly includes that authority.
7. If evidence contradicts the proposed correction, stop and record the result
   rather than broadening the change.

## Closing a package

Update the package status and record:

- source and documentation changes;
- commands and retained evidence;
- acceptance results;
- compatibility implications;
- unresolved questions; and
- any separately authorized downstream or release work.

Closed packages are historical execution records. Later work should create a
new package rather than silently rewriting the scope or conclusions of a closed
one.
