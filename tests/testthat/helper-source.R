if (!"paperrep" %in% loadedNamespaces()) {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = TRUE)
  invisible(lapply(list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE), source))
}

