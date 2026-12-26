# messages say what to do

    Code
      cas_download("abc", "copy", layers)
    Message
      i Going on without the folder no/such/drive: there is no folder no/such.
    Condition
      Error in `cas_download()`:
      ! The result abc is not available.
      x It is not in the folder far
      x Cannot use the folder no/such/drive: there is no folder no/such
      i Run the pipeline again: it builds what is missing.

---

    Code
      cas_download("0123456789abcdef", "copy", layers)
    Condition
      Error in `cas_download()`:
      ! The result 0123456789abcdef is not available.
      x The file in the folder far is damaged
      x Cannot use the folder no/such/drive: there is no folder no/such
      i Delete the damaged file, then run the pipeline again: `tarchive::cas_purge(tarchive::cas_local(path = "far"), keys = "0123456789abcdef", keep = NULL, dry_run = FALSE)`

---

    Code
      cas_upload("abc", "far", layers)
    Condition
      Error in `cas_upload()`:
      ! tarchive stores single files, and 'far' is a folder.
      i Return the files one by one with `tarchetypes::tar_files()`, or pack the folder into one file.

