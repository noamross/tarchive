# tarchive

R package: content-addressed stores for {targets} in layers (folder, S3, GitHub release, Actions cache), with uploads that do not hold up the pipeline.

## Read first

| Task | Read |
|---|---|
| Any change | `docs/decisions.md` |
| How the parts work together, where a file comes from | `docs/architecture.md` |
| A new layer | the comments in `R/layers.R`, then `R/cas_local.R` as the smallest example |

## Layout

| Path | What |
|---|---|
| `R/tar_cas_layered.R` | the value for `repository` |
| `R/cas_objects.R` | the functions that {targets} calls for each result |
| `R/layers.R`, `R/cas_local.R`, `R/cas_s3.R`, `R/cas_release.R`, `R/cas_actions_cache.R` | the layers |
| `R/uploader.R` | what happens at the start and at the end of `tar_make()`, and the process beside it |
| `R/queue.R`, `R/cas_push.R` | the list of what waits, and sending it |
| `R/cas_status.R`, `R/cas_purge.R` | look at layers, delete from them |
| `R/cas_adopt.R` | take over the results of a pipeline that ran without this package |
| `R/transfer.R` | time limits, new attempts after faults, and the requests that no package makes |
| `tests/testthat/` | one file for each file in `R/`; servers and pipelines in `helper-*.R`; messages in `_snaps/` |
| `.github/services/` | a pipeline that tries GitHub's stores for real |

## Run

```sh
Rscript -e 'devtools::document()'
R CMD INSTALL . && Rscript -e 'testthat::test_local(".", load_package = "installed")'   # tests start new processes, which need the installed package
Rscript -e 'testthat::test_local(".", load_package = "installed", filter = "s3")'       # needs versitygw: brew install versitygw
Rscript -e 'testthat::test_local(".", load_package = "installed", shuffle = TRUE)'      # after a change to the tests
air format .
gh workflow run services.yml --ref <branch>   # real Actions cache and a real release named store-test, which it leaves behind
```

## Conventions

- S3 requests go through {paws.storage}, GitHub's interface through {gh}. Write own requests only where no package exists.
- Processes come from {mirai}, under names that begin with `tarchive`. Never use its objects in a finalizer: at the end of R they are gone already.
- The text that `tar_cas_layered()` returns is part of every pipeline's metadata. If it changes, {targets} builds everything again. So the functions in it only call exported functions of this package, and keep their names and arguments. Settings such as `upload` and limits stay out of it.
- Credentials never enter that text, the list of waiting results or a message.
- A layer that does not answer stops the lookup. It must never look like "nothing is there". Every request has a time limit.
- Text from errors, servers and metadata is data: put it into messages as `{value}`, never as the message itself, and never evaluate it.
- Deleting shows first what it would delete.

## Keys

Names only: `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_REGION`, `GITHUB_PAT`, `ACTIONS_RESULTS_URL`, `ACTIONS_RUNTIME_TOKEN`. Tests use invented ones.

## Standing approvals

| Date | What | Scope |
|---|---|---|
| 2026-12-25 | Commit, push feature branches, open pull requests, run Actions, the first push to `main`, one pre-release `store-test` made and deleted for a test | this repository |
