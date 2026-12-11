.onAttach <- function(libname, pkgname) {
    if (!isTRUE(getOption("gnafr.verbose", TRUE))) return(invisible())
    version <- unname(getNamespaceVersion(pkgname))
    packageStartupMessage(paste(.index_banner(version), collapse = "\n"))
}

.onUnload <- function(libpath) {
  con <- .gnafr_env$scoring_con
  if (!is.null(con)) try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
}
