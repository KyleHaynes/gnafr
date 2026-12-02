# Is there nothing to show? length() is the COLUMN count for a data frame, so
# it cannot answer this on its own: a query that returned no rows still has its
# columns. Anything with a dim() is judged on its rows, everything else on its
# length.
.view_is_empty <- function(x) {
    if (is.null(x)) return(TRUE)
    d <- dim(x)
    if (!is.null(d)) return(any(d == 0L))
    length(x) == 0L
}

#' @name View
#' @title Invoke a Data Viewer
#' @description Invoke a spreadsheet-style data viewer on a matrix-like R object.
#' @param x An \R object which can be coerced to a data frame.
#' @param envir Optional. Where to take the \code{View()} function from, given as a name or a
#'        position on the search path (e.g. \code{"package:utils"} or \code{2}), as accepted by
#'        \code{\link[base]{as.environment}} (an environment object is also accepted). Note this
#'        is a search path reference, not an environment object. The default (\code{NULL}) walks
#'        the whole search path and uses the first \code{View()} found other than this one. Supply
#'        it to bypass a viewer attached higher up the search path. If no \code{View()} is found
#'        there, the native \R data grid is used. More than one reference may be supplied, in
#'        which case they are tried in order.
#' @param title Optional. Title for the viewer window. Unlike
#'        \code{\link[utils]{View}}, which prefixes the name of \code{x} with
#'        \dQuote{Data:}, this defaults to the expression passed to \code{x} on its
#'        own.
#' @details A wrapper around \code{\link[utils]{View}} that allows the user to suppress the data
#'          viewer using \code{options(suppress = TRUE)}. Intended for use when re-running unchanged
#'          code. For more detail on the original function see \code{\link[utils]{View}}.\cr
#'          \cr
#'          The default behaviour of \code{\link[utils]{View}} is slightly changed to return a
#'          message when \code{x} is empty, rather than throw an error. An object with no rows
#'          counts as empty, so viewing a query that returned nothing says so instead of
#'          failing.\cr
#'          \cr
#'          If using the VSCode IDE and have the R extension installed, it will default to the
#'          integrated Viewer: the first \code{View()} found on the search path other than this
#'          one is used. Both the current extension (3.x, whose \code{sess} package rebinds
#'          \code{View} in the \code{utils} namespace \emph{and} in \code{"package:utils"}) and
#'          older versions (which attached their viewer in \code{"tools:vscode"}) are supported.\cr
#'          With older versions this can be undone with
#'          \code{rm(View, envir = as.environment("tools:vscode"))}. With the current extension it
#'          cannot: there is no \code{"tools:vscode"} to remove \code{View} from, and the rebound
#'          \code{"package:utils"} binding is locked against removal.\cr
#'          \cr
#'          Use \code{envir} to pick the environment the viewer is taken from. This bypasses any
#'          \code{View()} attached above it, such as the \code{"tools:vscode"} viewer of older
#'          extension versions. It cannot recover the native grid under the current extension,
#'          which rebinds \code{View} in \code{"package:utils"} itself.\cr
#'          \cr
#'          \code{\link{View2}} is the same function without the \code{envir} argument, for when
#'          the search path walk is all that is wanted.
#' @author Kyle Haynes, \email{kyle.haynes@@treasury.qld.gov.au} &
#'         Jonathon Istria, \email{jonathon.istria@@treasury.qld.gov.au}.
#' @seealso \code{\link[utils]{View}}, \code{\link{View2}}.
#' @examples
#' \dontrun{
#' # Use whichever viewer the session provides (VS Code, RStudio, Rgui).
#' View(mtcars)
#'
#' # Take View() from "package:utils", bypassing any viewer attached above it
#' # (e.g. the "tools:vscode" viewer of older R extension versions).
#' View(mtcars, envir = "package:utils")
#'
#' # Suppress the viewer when re-running unchanged code.
#' options(suppress = TRUE)
#' View(mtcars)
#' options(suppress = FALSE)
#' }
#' @export
View <- function(x, title, envir = NULL) {
    # Suppress the data viewer when required and return an informative message.
    if (identical(getOption("suppress"), TRUE)) {
        .view_suppressed_message()
        return(invisible(x))
    }

    # Record the expression passed to x as a character string.
    x_unevaluated <- deparse1(substitute(x))

    # Return a message if `x` is empty.
    # length() counts COLUMNS for a data frame, so a result with columns but no
    # rows - the single likeliest thing to be viewed after a query returns
    # nothing - fell through to the viewer and, on the native Rgui path, raised
    # "invalid 'x' argument": the very error this message replaces.
    if (.view_is_empty(x)) {
        cli::cli_inform("{.arg {x_unevaluated}} is empty")
        return(invisible(NULL))
    }

    # If no title is supplied, use the expression passed to `x`.
    if (missing(title)) {
        title <- x_unevaluated
    }

    # Get the View() function from the specified environment(s) or else from the top of the search
    # path (excluding this package's own viewers). If an IDE provides its own View() function, it
    # will be at the top of the search path unless the user has attached an alternate View()
    # function above it.
    viewer <- .view_find_viewer(sys.function(), envir)

    # Call the View() function. If no other View() function was found, the `utils` package is not
    # attached (or `envir` pointed somewhere without one): use the native data grid.
    if (is.function(viewer)) {
        viewer(x, title)
    } else {
        .view_native(x, title)
    }
}


#' @title Invoke a Data Viewer
#'
#' @description Invoke a spreadsheet-style data viewer on a matrix-like R object.
#'
#' @inheritParams View
#'
#' @details Identical to \code{\link{View}} but without the \code{envir} argument: the viewer is
#'          always the first \code{View()} found on the search path other than this package's own,
#'          falling back to the native \R data grid when there is none. As with
#'          \code{\link{View}}, the viewer can be suppressed with \code{options(suppress = TRUE)},
#'          and an empty \code{x} returns a message rather than an error.
#'
#' @author Kyle Haynes, \email{kyle.haynes@@treasury.qld.gov.au} &
#'         Jonathon Istria, \email{jonathon.istria@@treasury.qld.gov.au}.
#'
#' @seealso \code{\link{View}}, \code{\link[utils]{View}}.
#'
#' @examples
#' \dontrun{
#' View2(mtcars)
#'
#' options(suppress = TRUE)
#' View2(mtcars)
#' options(suppress = FALSE)
#' }
#'
#' @export
View2 <- function(x, title) {
    # Suppress the data viewer when required and return an informative message.
    if (identical(getOption("suppress"), TRUE)) {
        .view_suppressed_message()
        return(invisible(x))
    }

    # Record the expression passed to x as a character string.
    x_unevaluated <- deparse1(substitute(x))

    # Return a message if `x` is empty.
    # length() counts COLUMNS for a data frame, so a result with columns but no
    # rows - the single likeliest thing to be viewed after a query returns
    # nothing - fell through to the viewer and, on the native Rgui path, raised
    # "invalid 'x' argument": the very error this message replaces.
    if (.view_is_empty(x)) {
        cli::cli_inform("{.arg {x_unevaluated}} is empty")
        return(invisible(NULL))
    }

    # If no title is supplied, use the expression passed to `x`.
    if (missing(title)) {
        title <- x_unevaluated
    }

    # Walk the search path for a View() other than this package's own.
    viewer <- .view_find_viewer(sys.function(), NULL)

    if (is.function(viewer)) {
        viewer(x, title)
    } else {
        .view_native(x, title)
    }
}


# Message shown when `options(suppress = TRUE)`.
.view_suppressed_message <- function() {
    cli::cli_inform(
        "The data viewer has been suppressed. You can toggle suppression off with: {.run
        [options(suppress = FALSE)](base::options(suppress = FALSE))}"
    )
}


# Find a `View()` function to delegate to.
#
# `self` is the calling wrapper (`sys.function()`), skipped so the wrapper never calls itself.
# Candidates living in this package's namespace are skipped too, so `View()` can't land on
# `View2()` (or on a copy of either) and recurse.
#
# `envir` is NULL (walk the whole search path, in order) or one or more search path references
# (name or position) as accepted by `as.environment()`; an environment object also works.
#
# Each reference is resolved with `as.environment()` -- NOT with `eval(parse(text = ))`, and not
# left to `get0()`:
#   * `eval(parse(text = "package:utils"))` treats the reference as R code, so it is parsed as a
#     call to `:` and errors with "object 'package' not found".
#   * `get0(envir = <number>)` takes a number as a *stack frame* number, not a search path
#     position, so it reads whatever call frame happens to sit there (or errors with "not that
#     many frames on the stack") and never looks at the search path at all.
.view_find_viewer <- function(self, envir = NULL) {
    # Where the wrappers were defined: this package's namespace when installed, or wherever the
    # file was sourced. Both wrappers are collected so `View()` can never delegate to `View2()`
    # (or to a copy of either) and recurse, however they were attached.
    home <- environment(self)
    own <- c(
        list(self),
        Filter(is.function, mget(
            c("View", "View2"),
            envir = home, ifnotfound = list(NULL, NULL), inherits = FALSE
        ))
    )
    # Only installed packages get the blanket namespace guard; a sourced file lives in the global
    # environment, which must stay searchable.
    home_namespace <- if (isNamespace(home)) home else NULL

    specs <- if (is.null(envir)) {
        as.list(seq_along(search()))
    } else if (is.environment(envir)) {
        list(envir)
    } else {
        as.list(envir)
    }

    for (spec in specs) {
        target <- tryCatch(as.environment(spec), error = function(e) NULL)
        if (!is.environment(target)) {
            stop(sprintf(
                paste0(
                    "Can't resolve `envir = %s`.\n",
                    "  * Supply a search path name or position, e.g. \"package:utils\" or 2.\n",
                    "  * Currently attached: %s"
                ),
                deparse1(spec), paste(search(), collapse = ", ")
            ), call. = FALSE)
        }

        candidate <- get0("View", envir = target, inherits = FALSE)
        if (!is.function(candidate)) next
        if (any(vapply(own, identical, logical(1L), y = candidate))) next
        if (!is.null(home_namespace) && identical(environment(candidate), home_namespace)) next
        return(candidate)
    }

    NULL
}


# The native R data grid, as `utils::View()` would call it. Only reached when no other `View()`
# is available, which also means `utils::View()` itself can't be used to get here.
.view_native <- function(x, title) {
    x0 <- as.data.frame(x)
    cols <- as.list(format.data.frame(x0))
    rn <- row.names(x0)
    if (any(rn != seq_along(rn))) {
        cols <- c(list(row.names = rn), cols)
    }
    if (!length(cols) ||
        !all(vapply(cols, is.atomic, logical(1L))) ||
        !max(lengths(cols))) {
        stop("invalid 'x' argument", call. = FALSE)
    }
    data_viewer <- get("C_dataviewer", envir = asNamespace("utils"))
    invisible(.External2(data_viewer, cols, title))
}


# `isViewOverride()` attempts to determine whether the `View(...)` function is not the handler
# RStudio uses. Add a concession for `internal::View()` and for this package's wrappers, which
# would otherwise look like an override and make RStudio fall back to the original viewer.
    # source: https://github.com/rstudio/rstudio/blob/6c72909b58ca175be18c55214c22fcc04b64a1eb/src/cpp/session/modules/SessionDataViewer.R#L537
#
# Not called on attach: it rewrites an RStudio internal, so opt in explicitly (e.g. from
# .Rprofile or .onAttach) if that is wanted. Returns TRUE when the patch was applied.
#' @noRd
update_rstudio_view <- function() {
    if (!identical(.Platform$GUI, "RStudio")) return(invisible(FALSE))

    # `.rs.addFunction` lives in RStudio's own attached environment, so fetch it rather than
    # calling it directly (it does not exist at build time, nor in any other front end).
    tools_rstudio <- tryCatch(as.environment("tools:rstudio"), error = function(e) NULL)
    if (!is.environment(tools_rstudio)) return(invisible(FALSE))
    add_function <- get0(".rs.addFunction", envir = tools_rstudio, inherits = FALSE)
    if (!is.function(add_function)) return(invisible(FALSE))

    # Namespaces whose View() is allowed to sit in the stack without counting as an override.
    allowed <- unique(c("internal", environmentName(topenv(environment()))))

    add_function("isViewOverride", function() {
        # check to see if View has been overridden: find the View() call in the
        # stack and examine the function being evaluated there
        for (i in seq_along(sys.calls()))
        {
            callee <- sys.call(i)[[1L]]
            # Match `View()`, `View2()` and the `pkg::View()` forms.
            name <- if (is.call(callee)) {
                deparse(callee[[length(callee)]])
            } else {
                deparse(callee)
            }

            if (name %in% c("View", "View2")) {
                fun <- sys.function(i)
                env <- environment(fun)
                namespace <- if (is.environment(env)) environmentName(topenv(env)) else ""

                # the first statement in the override function should be a call to
                # .rs.callAs
                return(
                    !identical(deparse(body(fun)[[1L]]), ".rs.callAs")
                    && !(namespace %in% allowed)
                )
            }
        }
        # if we can't find View on the callstack, presume the common case (no
        # override)
        FALSE
    })

    invisible(TRUE)
}
