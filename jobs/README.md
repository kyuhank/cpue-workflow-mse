# Run and inspect a job

Each `jobs/<job>/run.R` defines `calculate(context)` and returns the job's
result as a named list. The job guides say what each job reads and which
settings it uses.

```sh
make runtime JOB=mse_prepare
make run JOB=mse_prepare CONTEXT="$PWD/examples/context.json" OUT=/absolute/new-folder
```

## The context

A context is a JSON file with `key` (the job name), `settings`,
`job_settings`, `run_id` and `parents`: the saved results of the upstream jobs,
named by job. Submission and quality check also receive `source`; extract
receives `extracted`, the saved SQL and the rows it selected. The coordinator
owns the SQLite snapshot and runs the queries; the jobs here only read the
context.

## The image

`runtime.json` gives the default image (pinned by digest), its platform and its
package page. An entry under `jobs` changes the image for one job:

```json
{"jobs": {"mse_prepare": {"image": "registry.example/project@sha256:<64 hex digits>"}}}
```

A local image ID (`sha256:<64 hex digits>`) is also accepted and recorded as
local. `make runtime` prints the image a job will use.

`make run` checks the image, then calls `make inside-job` in a container with
the source read-only, one writable output folder and no network. It pulls a
missing image unless `PULL=never`; `TIMEOUT=300` limits each Docker command. An
image restored from an offline copy has no registry digest: pass
`RUNTIME=/absolute/runtime-identity.json` with its saved image ID and layers.

The output folder then holds `response.json` (`result` and `effects`),
`context.json`, `runtime-selected.json`, `runtime-identity.json`,
`runtime-info.json`, `execution.json` and the logs. Use a new folder for each
run. The coordinator keeps the input checksums and run IDs.

## Reports

To render a report from a saved result, put `report-data.json`
(`result` and `record`) in a writable folder and run, inside the image and from
the repository root:

```sh
make render JOB=mse_prepare REPORT_DIR=/io
```

This reads saved values only; it never calls `calculate()`. It writes
`report.html`, `report.pdf` (Quarto and Typst), the Quarto and Typst sources,
the plots and `rendering.json` with the software versions and file checksums.
`make info JOB=<job>` inside the image prints the R, package and Quarto
versions.
