# WB_VegBasedDrainage development instructions

These instructions apply to this module and its subdirectories.

## Scope and conventions

- Treat this repository as a SpaDES module, not an R package.
- Keep changes focused on the requested task; preserve unrelated user changes.
- Follow nearby naming and formatting conventions. Avoid whole-file reformatting.
- Use the base R pipe (`|>`) when a pipe is appropriate.
- Keep reusable helpers in `R/` and module lifecycle and event wiring in
  `WB_VegBasedDrainage.R`.

## Function documentation

- Document every new function. When modifying a function, add missing
  documentation and update existing documentation to match its behavior.
- Place a concise roxygen-style comment block immediately above the function.
  This also applies to internal helpers; do not add `@export` unless required.
- Include a short purpose statement, an `@param` entry for each argument, and
  an `@return` description. Describe types, units, defaults, allowed values,
  and missing-value handling where relevant.
- Document side effects such as changes to simulation state, files, caches,
  network access, random-number state, or worker processes. State when a
  function is used only for its side effects.
- Explain important assumptions, validation failures, and non-obvious
  limitations. Add a small example when it meaningfully clarifies usage;
  examples must not require large downloads or simulations.
- Document the process inside every function with short, plain-language `#`
  comments before its main steps. Cover validation, preparation, processing,
  and output where applicable, including important branches and side effects.
  For a small helper, one process comment is enough. Explain intent and reasons
  without narrating every line or repeating the function header.
- Keep process comments up to date whenever the implementation changes.
  Do not generate package documentation infrastructure solely to support
  these comment blocks.

## Tests and verification

- Add or update focused `testthat` tests for changed behavior in `tests/testthat/`.
- Prefer small synthetic inputs and temporary files. Avoid network access,
  production caches, and large simulation runs in unit tests.
- Run relevant tests when feasible and report what was run and any limitations.
  Do not describe execution checks as evidence of scientific accuracy.

## Data safety and user-facing documentation

- Preserve source data, existing checksum registrations, and failed-run evidence.
  Do not silently replace a registered checksum after a mismatch.
- Keep caching dependencies explicit; do not weaken verification to improve speed.
- Update `README.md` when parameters, defaults, inputs, outputs, or observable
  behavior change. Use the term "checksum" in user-facing documentation.
- Do not commit generated rasters, models, caches, or simulation outputs unless
  explicitly requested.
