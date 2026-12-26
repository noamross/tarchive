# messages say what would be deleted

    Code
      cas_purge(layer)
    Condition
      Error in `cas_purge()`:
      ! '_targets' has no metadata of a pipeline, so it is unknown which results are in use.
      i Name the stores of your pipelines in `keep`, or set `keep = NULL` to protect nothing.

---

    Code
      cas_purge(layer, keep = NULL)
    Message
      Would delete 3 results (3 kB) of 3 (3 kB) in the folder cas.
      i Set `dry_run = FALSE` to delete them.

---

    Code
      cas_purge(layer, keep = NULL, max_size = 1500, dry_run = FALSE)
    Message
      Deleted 2 results (2 kB) of 3 (3 kB) in the folder cas.

---

    Code
      cas_list(cas_actions_cache())
    Message
      i Going on without the GitHub Actions cache: it exists only in GitHub Actions.
    Condition
      Error in `cas_list()`:
      ! Cannot use the GitHub Actions cache: it exists only in GitHub Actions.

