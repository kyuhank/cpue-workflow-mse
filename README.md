# Traceable CPUE Workflow: MSE jobs

R code for the last 6 of the 22 jobs in the
[Traceable CPUE Workflow](https://github.com/kyuhank/cpue-workflow-demo):
trial preparation, three management procedures, their comparison and the MSE
report. The coordinator runs each job from a fixed commit of this repository. The
operating models are the four Schaefer fits from the
[assessment jobs](https://github.com/kyuhank/cpue-workflow-assessment), which use
the indices from the [CPUE jobs](https://github.com/kyuhank/cpue-workflow-cpue).

## Method

`mse_prepare` starts each fitted case at its next-year biomass and draws one set
of seeded growth and observation errors. All three procedures face the same
trials:

- constant catch: keep catch at its recent mean;
- index rule: scale catch by the three-year mean observed index;
- buffered rule: index steps, a catch buffer (`mse_buffer`) and a 15% limit on
  the annual change in advice.

Realised catch is capped at 40% of the true starting biomass in every procedure,
so low-biomass statistics hold only with that cap. Cases and scenarios have equal
weight; they are not estimated probabilities. The fits inherit an unvalidated
link between one fleet's CPUE and stock-wide abundance. There are no calibrated
risk estimates and no advice for a real fishery.

## Run a job

You need R with `jsonlite`, Make and Docker on the host; the pinned image in
`runtime.json` holds the rest.

```sh
make runtime JOB=mse_prepare     # show the image the job uses
make run JOB=mse_prepare CONTEXT="$PWD/examples/context.json" OUT=/absolute/new-folder
make test                        # adapter and report checks, no Docker needed
```

`examples/context.json` is a small synthetic input that shows the interface. In
the workflow the coordinator writes the context from saved upstream results. See
the [job guide](jobs/README.md) for the context fields and for rendering a report
from a saved result.

## Layout

| Path | Holds |
| --- | --- |
| `R/mse.R` | trial set-up, procedures and summaries |
| `R/assessment-recurrence.R` | the Schaefer biomass recurrence, copied from the assessment repository |
| `R/common.R` | input checks and small helpers |
| `jobs/<job>/` | `run.R`, which defines `calculate(context)`, and a short guide |
| `R/adapter.R`, `R/runtime.R`, `scripts/` | reading the context, choosing the image, running in Docker |
| `R/render.R`, `reports/`, `jobs/mse_report/report.qmd` | report pages from saved results |
| `tests/` | checks of the adapter and the report code |
| `runtime.json` | the pinned image |
| `SOURCE.json` | where the library code and its copied parts came from, with checksums |

`R/common.R`, `R/adapter.R`, `R/runtime.R`, `R/render.R`, `scripts/`, `tests/`
and `Makefile` are the same in the three analysis repositories. Change them
together.

MIT licence.
