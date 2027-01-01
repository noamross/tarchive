# tarchive

Keeps the results of a [targets](https://docs.ropensci.org/targets/) pipeline in several places at once: on your computer, in an S3 bucket, in a GitHub release or in the cache of GitHub Actions. Another computer, a colleague or an automatic run takes finished results from there and builds only what changed.

- Every result is stored under a hash of its content. Equal results are stored once, and nothing is overwritten.
- A result is read from the nearest place that has it. What comes from far away is checked against its hash, and the folder on your computer keeps a copy.
- Uploads need not hold up the pipeline. They run at its end, beside it, or when you ask for them.
- Places can have limits. Then the oldest results make room for new ones.

The package is new and may still change. It is tested with the S3 server [versitygw](https://github.com/versity/versitygw), with GitHub's releases and with the cache of GitHub Actions, but not yet with Amazon S3 or Cloudflare R2.

## Install

```r
pak::pak("noamross/tarchive")
# already built, from r-universe: install.packages("tarchive", repos = c("https://noamross.r-universe.dev", getOption("repos")))
# pak also installs what targets needs on Linux; with install.packages() first: apt-get install libglpk40
# for S3:       install.packages("paws.storage")
# for releases: install.packages("gh")
```

## Use

```r
# _targets.R
library(targets)
tar_option_set(
  repository = tarchive::tar_cas_layered(
    tarchive::cas_local("~/targets-cas"),
    tarchive::cas_s3("my-bucket", prefix = "my-project")
  )
)
```

`cas_s3()` needs a bucket that exists. It takes credentials from `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY` or from a profile in `~/.aws` or from the machine's role. For Amazon, the region comes from `AWS_REGION` or the profile. For another service, give its address as `endpoint =`.

`tar_make()` works as before. **For files that you edit yourself, keep the normal store:**

```r
tar_target(data_file, "data.csv", format = "file", repository = "local")
```

Otherwise targets does not notice your edits, and can write the old version over them. This is so in every content-addressed store of targets, also in its own. Files that a target makes are stored like other results, but a target cannot return a folder.

To share the results, commit the file `_targets/meta/meta`: it says which result belongs to which code. First check with `cas_status()` that the bucket has all of them. Whoever has your code, this file and access to the bucket gets every finished result without building it.

| Place | Who can use it | What you need | Good to know |
|---|---|---|---|
| `cas_local()` | you, or everybody with access to the folder | nothing | Several copies and branches of a project can share one folder. |
| `cas_s3()` | everybody with credentials | a bucket | Works with Amazon S3 and compatible services such as Cloudflare R2, Tigris and MinIO. |
| `cas_release()` | everybody who can read the repository, without an account if it is public | a GitHub token to store results | [At most](https://docs.github.com/en/repositories/releasing-projects-on-github/about-releases#storage-and-bandwidth-quotas) 1,000 files per release, each under 2 GiB. |
| `cas_actions_cache()` | runs of GitHub Actions in the same repository | one more step in the workflow | GitHub [deletes](https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching#usage-limits-and-eviction-policy) what was not used for 7 days, and takes 200 new results per minute. More of them wait. |

Name the nearest place first. A place that you cannot use where you are is left out with a message, so the same definition works on your computer, for a colleague without credentials and in GitHub Actions.

## Start with a pipeline that has already run

A pipeline that has run without tarchive keeps its results in `_targets/objects`. To move them into the layers without building them again, put `tar_cas_layered()` into `_targets.R`, set `repository = "local"` for your input files, and do not run `tar_make()` yet. Then:

```r
tarchive::cas_adopt() # says what it would do
tarchive::cas_adopt(dry_run = FALSE) # does it
```

`?cas_adopt` says what is left out, and what to do afterwards.

## When results are sent

| `upload =` | Results are sent | For |
|---|---|---|
| `"after"` (default after a `cas_local()`) | at the end of `tar_make()`, also if a target failed | most projects |
| `"background"` | by another process while the pipeline works, the rest at the end | long runs, large results |
| `"now"` | inside each target, which waits for it | workers on several computers, machines that can stop at any moment |
| `"manual"` | when you call `cas_push()` | slow or metered connections |

`"after"`, `"background"` and `"manual"` need `cas_local()` as the first place, where results wait. Without it, the default is `"now"`.

With `cas_local()` first, what could not be sent stays on a list, for example without a network or without credentials. `cas_push()` sends it, and so does the end of the next run, except with `upload = "manual"`. `cas_status()` shows what each place has.

**With workers on other computers, set `upload = "now"`.** They look for results of other targets as soon as they need them. Their own results they send at once in any case. They need the same access as the pipeline. If a worker cannot send a result to any other place, its target fails, because the result would be lost.

## In GitHub Actions

```yaml
permissions:
  contents: write # only for cas_release()
steps:
  # ... check out, install R and the packages ...
  - uses: actions/github-script@v9 # only for cas_actions_cache()
    with:
      script: |
        for (const name of ['ACTIONS_RESULTS_URL', 'ACTIONS_RUNTIME_TOKEN'])
          core.exportVariable(name, process.env[name])
  - run: Rscript -e 'targets::tar_make()'
    env:
      GITHUB_PAT: ${{ secrets.GITHUB_TOKEN }} # only for cas_release()
  - run: Rscript -e 'tarchive::cas_push()' # fails if something could not be sent
    if: always() # pull requests from forks get no secrets, so exclude them here if you use S3
    env:
      GITHUB_PAT: ${{ secrets.GITHUB_TOKEN }}
```

The metadata, `_targets/meta/`, has to come along from run to run as well: through git, or with the actions [`targets-store`](https://github.com/noamross/r-cloud-pipelines#in-github-actions). With `cache-token: 'true'`, their `restore` step does the work of the step `github-script` too.

## Delete old results

Every new version of a result is one more file. With limits, the oldest go at the end of each run that built something:

```r
tarchive::cas_local("~/targets-cas", max_size = 20e9) # 20 GB
# tarchive::cas_s3("my-bucket", max_days = 90)
# tarchive::cas_release("owner/name", max_n = 900)
```

Results that the pipeline uses or still has to send always stay. You can change limits at any time: nothing is built again.

By hand:

```r
folder <- tarchive::cas_local("~/targets-cas")
tarchive::cas_purge(folder) # shows what no target uses any more
tarchive::cas_purge(folder, dry_run = FALSE) # deletes it
# tarchive::cas_purge(folder, max_days = 30) # shows only what was not used for 30 days
```

If other projects or branches use the same place, name their stores in `keep`. Limits know only the pipeline that is running, so make them generous in a place that several share.

## Trust

Reading an R object can run code. Use only stores and metadata of people you trust. For the same reason, targets asks before it reads such results outside a pipeline. In scripts, set the environment variable `TAR_ASK=false`.

## Origin

The package grew out of a proposal by Emma Mendelsohn, Nathan Layman and Noam Ross.

## License

[MIT](LICENSE.md)
