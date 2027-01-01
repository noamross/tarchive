# tarchive (development version)

* `cas_adopt()` takes over the results of a pipeline that ran without tarchive: it puts them into the layers and changes the metadata, so that nothing is built again.

# tarchive 0.1.0

First release.

* `tar_cas_layered()` keeps the results of a targets pipeline in layers: a folder (`cas_local()`), an S3 bucket (`cas_s3()`), a GitHub release (`cas_release()`) and the cache of GitHub Actions (`cas_actions_cache()`).
* Results are sent at the end of `tar_make()`, beside it, inside each target, or with `cas_push()`.
* `cas_status()`, `cas_list()` and `cas_purge()` show and delete what layers hold. Layers can have limits. The cache of GitHub Actions can only be checked with `cas_status()`.
* Needs R 4.1.0 and targets 1.11.0 or later. S3 needs paws.storage, releases need gh.
* Not tested with Amazon S3 or Cloudflare R2 themselves.
