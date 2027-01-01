# Decisions

`agreed`: the maintainer decided it. `proposed`: made while writing, not confirmed yet.

| Date | Decision | Status | Where / by |
|---|---|---|---|
| 2026-12-25 | The first version has four layers: folder, S3, GitHub release, Actions cache. | agreed | maintainer |
| 2026-12-25 | All ways to upload exist: at the end of `tar_make()`, beside the pipeline, inside each target, by hand. | agreed | maintainer |
| 2026-12-25 | The maintainer is the author. The README credits the proposal. Licence MIT. | agreed | maintainer |
| 2026-12-25 | Tests of S3 run against versitygw. | agreed | maintainer |
| 2026-12-25 | All S3 requests go through {paws.storage}, no own client. | agreed | maintainer, `R/cas_s3.R` |
| 2026-12-25 | {mirai} runs the uploads and hands them out. One paws client sends one file at a time, so more processes pay: with 50 ms per round trip, 200 files of 2 kB took 12.9 s in one process and 2.0 s in eight. {callr} is no longer used. | agreed, details proposed | maintainer, `R/cas_push.R`, `R/uploader.R` |
| 2026-12-25 | The list of what waits stays on disk behind {mirai}: when the first process ended, only 2 of 5 tasks were done with every setting of `autoexit`, and workers of {crew} cannot add to another process's queue. There is one list for each set of layers, so that two first folders before the same bucket do not mix. | proposed | `R/queue.R` |
| 2026-12-25 | Old results can be deleted by hand: by age, size, number, key and use. The functions keep what the named pipelines use or still have to send, and only say what they would do until `dry_run = FALSE`. | purging agreed, design proposed | maintainer, `R/cas_purge.R` |
| 2026-12-25 | Layers can have limits, as in {cachem}: `max_size`, `max_days`, `max_n`. Every limit counts, and the oldest results go first. Other than there, they count at the end of a run that built something, and never touch what the pipeline uses or still has to send. There is no limit by default. | limits agreed, design proposed | maintainer, `finish_run()` in `R/uploader.R` |
| 2026-12-25 | `upload` and limits are not in the text that {targets} saves. Otherwise a change of them would build everything again. | proposed | `check_layers()`, `queue_define()` |
| 2026-12-25 | Results are sent when the outermost function of {targets} on R's stack ends, not by a finalizer. R frees the objects of {mirai} before a finalizer uses them, which crashed R. It also works with `tar_make(callr_function = NULL)`, in a function and in `source()`. | proposed | `at_the_end()` in `R/uploader.R` |
| 2026-12-25 | Only the process that ran the pipeline sends and deletes at the end. A second `tar_make()` by mistake reads `_targets.R` before {targets} refuses it, and deleted results of the first one that were not in the metadata yet. | proposed | `has_run()` in `R/uploader.R` |
| 2026-12-25 | A worker on another machine that cannot send its result stops with an error. The target would otherwise count as done, and its result would be lost. | proposed | `cas_upload()` |
| 2026-12-25 | After one file has failed with all attempts, the rest of that layer waits for the next time. With a service that refused uploads, 8 results had held up the end of `tar_make()` for 165 s, now it is 27 s for any number. | proposed | `send_file()` |
| 2026-12-25 | Results also wait for a layer that cannot be used yet, and `cas_push()` then fails. A missing or misspelt secret would otherwise go unnoticed. The end of `tar_make()` passes over such layers without an error. | proposed | `later_layers()`, `push()` |
| 2026-12-25 | R's own functions handle files, not {fs}. One call per small file, the usual case here, took 4 times as long with {fs} 2.1.0 on a Mac and about 20 times as long on Linux. Only one large copy gained: 0.22 s instead of 0.28 s for 500 MB on the Mac, and next to nothing on a Linux file system that can clone files. What makes writing safe is the hidden name, the comparison of sizes and the renaming, with both. | proposed | `R/cas_local.R`; measured 2026-12-25 with R 4.6.2 |
| 2026-12-25 | Results are copied out of the folder, not linked. A program that changes its input file would damage the store. | proposed | `local_get()` |
| 2026-12-25 | {gh} makes the requests for releases, not {piggyback}, which reads the whole list of files again for every upload. Own requests remain for the Actions cache, which no package covers, and for public addresses of files. | proposed | `R/cas_release.R`, `R/cas_actions_cache.R` |
| 2026-12-25 | No cache package underneath. {cachem} is as fast on a folder, but takes one key per call, and its automatic deletion does not know what is in use or not sent yet. Its rules are used: reading counts as use, the oldest goes first, limits by size, age and number. {pins} makes 3 requests per upload and 6 per download where S3 needs 1. {R.cache}, {storr} and {memoise} store R objects, not files. | proposed | `R/cas_local.R` |
| 2026-12-25 | New attempts after faults are made in this package: paws.common 0.9.0 waits but does not send the request again, and {gh} gives up without a connection. | proposed | `try_again()` in `R/transfer.R` |
| 2026-12-25 | {paws} and {gh} have no time limit of their own, and {curl} waits 10 minutes for a silent server. R's `setTimeLimit()` ends their requests after a minute. Uploads get more, by their size. Downloads, whose size is not known, end with {curl}'s limit. | proposed | `with_limit()` in `R/transfer.R` |
| 2026-12-25 | A layer that cannot be used (no credentials, not in GitHub Actions) is left out with a message. A layer that does not answer, or credentials that do not work, stop the pipeline, because {targets} would otherwise build everything again. | proposed | `R/layers.R`, `cas_exists()` |
| 2026-12-25 | A downloaded file is checked against its hash. | proposed | `cas_download()` |
| 2026-12-25 | Only single files, no folders. | proposed | `cas_upload()` |
| 2026-12-25 | More than 20 keys in S3 are looked up by listing the folder of the bucket, fewer one by one. | proposed | `s3_has()` |
| 2026-12-26 | The text for {targets} holds `exists` as well as `list`. {targets} 1.12.1 leaves `exists` out beside `list`, but calls it for results that were stored with other layers, and stopped with `'what' must be a function or character string`. So `cue = tar_cue(repository = FALSE)`, which the help recommends for a change of layers, did not work. The text is new, so pipelines that already use this package build once more. | proposed | `tar_cas_layered()` |
| 2027-01-01 | `cas_adopt()` changes the column `repository` of `meta/meta` itself, because {targets} has no function for this. Only the last row of each result and of its pattern changes, and a copy is kept. | proposed | `write_repository()` |
| 2027-01-01 | `cas_adopt()` reads the layers from `tar_manifest()`. It does not read `upload`: results for later layers go on the list, and the next run or `cas_push()` sends them as the definition says. | proposed | `R/cas_adopt.R` |
| 2027-01-01 | Without a folder as the first layer, `cas_adopt()` sends the results one by one and says so first. It sends only what a layer does not have, and names layers that cannot be used. Metadata changes only after all are sent. | proposed | `R/cas_adopt.R` |
| 2027-01-01 | A pipeline counts as running as in {targets}: the process in `meta/process` exists and started at the recorded time. This needs {ps}, which {targets} already imports. | proposed | `is_running()` |
| 2027-01-01 | `cas_adopt()` takes over targets with a file format also without `repository = "local"`, and names them, because they can be input files. | proposed | `R/cas_adopt.R` |

## Open questions

| Raised | Question | Options | Evidence | Owner |
|---|---|---|---|---|
| 2026-12-25 | {targets} does not notice edits of input files in content-addressed stores, and overwrites them. Report it there? | an issue at {targets}; only the warning in the README, as now | the same happens with `targets::tar_repository_cas_local()` of version 1.12.1 | maintainer |
| 2026-12-25 | Can parts of this package go when paws.common 0.10.0 is on CRAN? | `s3_put_large()` and, for S3, `try_again()` | its development version repeats requests and has `upload_file()`, which sends parts at the same time | when it is released |
| 2026-12-25 | Should limits know other pipelines that share a folder? | each pipeline leaves the path of its store in the folder; only the time of the last use, as now | a pipeline that runs often enough keeps its results young | when somebody needs it |
| 2026-12-25 | Does it work with Amazon S3 and Cloudflare R2? | one run each with a test bucket, see [issue 16 of r-cloud-pipelines](https://github.com/noamross/r-cloud-pipelines/issues/16) | only versitygw is tested | maintainer: needs accounts |
| 2026-12-25 | Read results ahead, several at a time? | {mirai} for downloads as well; one at a time, as {targets} asks | reading 40 files of 2 kB one by one took 2.6 s with 50 ms per round trip | later |
| 2026-12-25 | How does {relic} fit in? | a layer; another way to name versions of the metadata | not looked at yet | later |
| 2026-12-26 | Report the missing `exists` to {targets}? | an issue: use `key %in% list(keys = key)` where `exists` is empty; leave it, as this package works around it | `targets:::store_has_correct_hash.tar_repository_cas()` of version 1.12.1 | maintainer |
| 2026-12-26 | Take over a store that was built without this package, so that nobody has to build a long pipeline again? | [issue 5](https://github.com/noamross/tarchive/issues/5): a function in 0.2, or a recipe | tried with a small pipeline: nothing was built again, and another computer could go on. Answered 2027-01-01 by the new function `cas_adopt()` | maintainer |
