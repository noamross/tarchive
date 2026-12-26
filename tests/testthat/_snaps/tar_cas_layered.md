# messages about definitions name what is missing

    Code
      tar_cas_layered()
    Condition
      Error in `tar_cas_layered()`:
      ! Name at least one layer, for example `cas_local()`.

---

    Code
      tar_cas_layered("here")
    Condition
      Error in `tar_cas_layered()`:
      ! Layers come from `cas_local()`, `cas_s3()`, `cas_actions_cache()` and `cas_release()`.

---

    Code
      tar_cas_layered(cas_local(), cas_local("far"), upload = "soon")
    Condition
      Error in `tar_cas_layered()`:
      ! `upload` must be one of "after", "background", "now", or "manual", not "soon".

---

    Code
      tar_cas_layered(cas_actions_cache(), upload = "after")
    Condition
      Error in `tar_cas_layered()`:
      ! `upload = "after"` needs `cas_local()` as the first layer, where results wait.

