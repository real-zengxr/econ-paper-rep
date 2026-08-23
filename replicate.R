#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script <- if (length(file_arg)) sub("^--file=", "", file_arg[[1]]) else "replicate.R"
root <- normalizePath(dirname(script), mustWork = TRUE)

source_files <- list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE)
invisible(lapply(source_files, source))

status <- paperrep_cli(commandArgs(trailingOnly = TRUE))
quit(save = "no", status = status)

