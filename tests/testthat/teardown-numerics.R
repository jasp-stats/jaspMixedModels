# Temporary diagnostics for platform-specific differences. Read only the
# already-staged candidates and leave all expectations in force.
local({
  for (path in list.files("_snaps", pattern = "[.]table[.]new[.]json$", full.names = TRUE, recursive = TRUE)) {
    ref <- sub("[.]new[.]json$", ".json", path)
    if (!file.exists(ref)) next
    a <- jsonlite::read_json(ref)$data
    b <- jsonlite::read_json(path)$data
    if (length(a) != length(b)) next
    for (i in seq_along(a)) {
      for (key in intersect(names(a[[i]]), names(b[[i]]))) {
        x <- a[[i]][[key]]
        y <- b[[i]][[key]]
        if (is.numeric(x) && is.numeric(y) && length(x) == 1 && length(y) == 1 &&
            is.finite(x) && is.finite(y) && x != y)
          cat(sprintf("snapshot-audit|%s|%d|%s|%.17g|%.17g\n", ref, i, key, x, y))
      }
    }
  }
})
