# How tarchive works

Checked at the first version, 2026-12-25.

## A result on its way

1. A target is done. {targets} hashes the file and calls the text that `tar_cas_layered()` made, which calls `cas_upload(key, path, layers)`.
2. The file goes into the first layer if that is a folder, first under a hidden name and then renamed, so that nobody sees half a file.
3. For every other layer, an empty file with the name of the key marks what still has to be sent. Workers of {crew} mark in the same place.
4. `push()` reads these marks, asks each layer what it has, and sends the rest. For more than about 10 files or 50 MB it starts up to 8 processes with {mirai}, which hands out one file at a time. A mark goes away when its file has arrived.

```
<store>/tarchive/<id of the layers>/layers.json     the layers, and the value of `upload`
<store>/tarchive/<id of the layers>/<number>/<key>  the layer with this number still needs this result
```

| `upload` | Who calls `push()` |
|---|---|
| `"after"` | the process of `tar_make()`, at its end |
| `"background"` | one process of {mirai} that looks at the marks five times per second, and the process of `tar_make()` for the rest |
| `"now"` | nobody at first: `cas_upload()` sends at once. The process of `tar_make()` makes up for what failed |
| `"manual"` | you, with `cas_push()` |

The marks are on disk because {mirai} keeps its queue in memory: when the process that filled it ends, tasks that have not started are lost.

If a layer still has a fault after all attempts for one file, the other files are not tried. They stay on the list. Otherwise a service that is down would hold up the end of `tar_make()` for each of them.

A worker on another machine has no process of `tar_make()` beside it that would send its results. It knows that because the environment variable `TARCHIVE_PIPELINE` is not set, and sends at once. If no other layer takes the result, and there is no metadata of a pipeline either, `cas_upload()` stops: the main process would never hear of the loss.

## The start and the end of a run

`tar_make()` reads `_targets.R`, which calls `tar_cas_layered()`, which calls `prepare_run()`. That writes `layers.json`, starts the process for `"background"`, and hangs `finish_run()` on the outermost function of {targets} on R's stack. In your own session that is `tar_make()`, in the process that {targets} starts for it `tar_callr_inner_try()`. Both read the script and run the pipeline. `finish_run()` sends what is left, and then deletes from layers with limits if the run has built something. The metadata is complete by then, so it knows what is in use.

It does neither if the file `meta/process` in the store names another process. Then `_targets.R` had an error, or {targets} refused the run because another process has the pipeline. That process may have results which are not in the metadata yet.

## A result on its way back

{targets} asks once per process which keys exist (`cas_exists()`). It asks the first layer, then the next one for what is missing. It leaves out the hashes of whole patterns, which {targets} asks for although no layer has a file for them. So a pipeline that has everything in the first folder needs no connection. Files that it finds in the first folder get a new time, which counts as use for limits. `cas_download()` takes the first copy that it finds, compares its hash with the key, and keeps a copy in the first layer.

## Taking over an ordinary store

`cas_adopt()` reads the layers from `tar_manifest()` of the script, and the results from the metadata. It stores the files under their hashes as `cas_upload()` does, but without sending them from a folder to the later layers: they go on the list. Last, it copies `meta/meta` and changes the column `repository` in the copy that {targets} reads. This file is internal to {targets}; tried with version 1.12.1.

## Where files come from

| Path | Made by | From |
|---|---|---|
| `man/`, `NAMESPACE` | `devtools::document()` | comments in `R/` |
| `<store>/cas/` in a user's project | `cas_upload()`, `cas_download()` | results |
| `<store>/tarchive/` in a user's project | `queue_define()`, `queue_add()` | the definition of the layers, results that wait |
| `<store>/meta/meta-before-cas_adopt-<time>` in a user's project | `cas_adopt()` | `meta/meta` |

## Services in the tests

| Service | In tests | For real |
|---|---|---|
| S3 | `versitygw`, a server in one file | not tried with Amazon S3 or Cloudflare R2 |
| GitHub releases, Actions cache | imitations in `tests/testthat/helper-github.R` | `.github/workflows/services.yml` |

## Live tests

`.github/workflows/services.yml` builds 15 small results and one of 30 MB, once for each way to upload, and sends them to a release and to the Actions cache. Another machine gets only the metadata. It has to find every result and to build nothing.

All four runs of 2026-12-25 passed: [1](https://github.com/noamross/tarchive/actions/runs/51887067269), [2](https://github.com/noamross/tarchive/actions/runs/51887620021), [3](https://github.com/noamross/tarchive/actions/runs/51890521702), [4](https://github.com/noamross/tarchive/actions/runs/51891113198). Seconds, lowest and highest of the four:

| | Actions cache | Release |
|---|---|---|
| `"manual"`: `tar_make()`, which sends nothing | 8.6 to 9.4 | 9.3 to 12.3 |
| `cas_push()` after it | 2.1 to 5.7 | 6.0 to 7.4, once 80 |
| `"now"`: `tar_make()` | 12.2 to 21.0 | 22.9 to 39.9 |
| `"after"`: `tar_make()` | 10.8 to 14.1 | 14.3 to 32.2 |
| `"background"`: `tar_make()` | 9.9 to 17.1 | 20.6 to 28.5 |
| Another machine: `tar_make()` with nothing to build | 0.7 to 1.9 | 1.7 to 3.0 |

GitHub takes a file for a release with very different speed: the same 21 MB took between 8.6 and 23.1 s from one computer within minutes, without a fault. The cause of the 80 s is not known. Since then, every request that is sent again is announced.
