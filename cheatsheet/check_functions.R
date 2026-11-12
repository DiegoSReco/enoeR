# ============================================================
#  cheatsheet/check_functions.R
#  Checks the code on the cheat sheet against the package source:
#    1. every enoeR function named on the sheet is exported in NAMESPACE;
#    2. every <code> snippet that calls an enoeR function parses as R, and
#       each call matches the function's formals (match.call(): no unknown
#       or misspelt arguments);
#    3. literal values given to match.arg()-style arguments (defaults that
#       are a character vector of choices) are valid choices.
#  Also lists exported functions that are not on the sheet.
#
#  Run from the package root (build.R sources it at the end):
#    "C:/Program Files/R/R-4.5.2/bin/Rscript.exe" cheatsheet/check_functions.R
#  Needs only base R: function definitions are parsed from R/*.R, so the
#  check uses the working-tree source, not an installed (older) enoeR.
# ============================================================

local({
  stopifnot(file.exists("DESCRIPTION"))
  html <- paste(readLines(file.path("cheatsheet", "enoeR-cheatsheet.html"),
                          encoding = "UTF-8", warn = FALSE), collapse = "\n")
  html <- gsub("(?s)<script.*?</script>|<style.*?</style>|<!--.*?-->", "", html, perl = TRUE)

  # Exports from NAMESPACE
  ns <- readLines("NAMESPACE", warn = FALSE)
  exports <- sub("^export\\((.*)\\)$", "\\1", grep("^export\\(", ns, value = TRUE))

  # Function definitions from R/*.R (evaluated in a private environment)
  env <- new.env()
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
    exprs <- parse(f, encoding = "UTF-8", keep.source = FALSE)
    for (e in exprs) try(eval(e, env), silent = TRUE)
  }

  unescape <- function(s) {
    s <- gsub("<[^>]+>", "", s)
    s <- gsub("&lt;", "<", s, fixed = TRUE); s <- gsub("&gt;", ">", s, fixed = TRUE)
    s <- gsub("&quot;", "\"", s, fixed = TRUE); s <- gsub("&hellip;", "...", s, fixed = TRUE)
    s <- gsub("&ndash;|&minus;", "-", s); s <- gsub("&nbsp;", " ", s, fixed = TRUE)
    gsub("&amp;", "&", s, fixed = TRUE)
  }
  text  <- unescape(html)
  pkg_re <- "\\b(enoe_[a-z_]+|inegi_[a-z_]+)\\s*\\("

  # 1. functions named anywhere on the sheet
  named <- unique(gsub("\\s*\\($", "", regmatches(text, gregexpr(pkg_re, text, perl = TRUE))[[1]]))
  not_exported <- setdiff(named, exports)

  # 2-3. snippets
  blocks <- regmatches(html, gregexpr("(?s)<code>.*?</code>", html, perl = TRUE))[[1]]
  blocks <- unique(vapply(blocks, unescape, ""))
  blocks <- blocks[grepl(pkg_re, blocks, perl = TRUE)]
  problems <- character()
  n_calls <- 0L
  dots_to <- list(enoe_panel = "enoe_join")   # where `...` is forwarded (see ?enoe_panel)
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    fn <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (fn %in% exports) {
      n_calls <<- n_calls + 1L
      def <- get(fn, envir = env)
      mc  <- tryCatch(match.call(def, e), error = function(err) err)
      if (inherits(mc, "error")) {
        problems <<- c(problems, sprintf("%s: %s", deparse1(e), conditionMessage(mc)))
      } else {
        fm <- formals(def)
        # names as written (no partial matching); those caught by `...` must
        # exist in the function they are passed to
        given <- names(as.list(e))[-1L]
        extra <- setdiff(setdiff(given[!is.na(given)], ""), names(fm))
        target <- dots_to[[fn]]
        bad <- if (is.null(target)) extra else setdiff(extra, names(formals(get(target, envir = env))))
        if (length(bad))
          problems <<- c(problems, sprintf("%s: unknown argument(s) %s", fn, paste(bad, collapse = ", ")))
        for (a in setdiff(names(mc)[-1L], "")) {
          if (!a %in% names(fm) || !is.call(fm[[a]])) next   # no default, or passed via ...
          d <- as.list(fm[[a]])
          if (identical(d[[1L]], as.name("c")) && length(d) > 2L &&
              all(vapply(d[-1L], is.character, TRUE)) && is.character(mc[[a]])) {
            choices <- unlist(d[-1L])
            if (!mc[[a]] %in% choices)
              problems <<- c(problems, sprintf("%s: %s = \"%s\" not in {%s}", fn, a, mc[[a]],
                                               paste(choices, collapse = ", ")))
          }
        }
      }
    }
    for (k in seq_along(e)[-1L]) if (!is.null(e[[k]])) walk(e[[k]])
  }
  for (b in blocks) {
    ex <- tryCatch(parse(text = b, keep.source = FALSE), error = function(err) err)
    if (inherits(ex, "error")) {
      problems <- c(problems, sprintf("does not parse: %s", gsub("\\s+", " ", b)))
      next
    }
    for (e in ex) walk(e)
  }

  not_on_sheet <- setdiff(exports, named)
  cat(sprintf("Cheat sheet check: %d enoeR functions named, %d snippets, %d calls checked.\n",
              length(named), length(blocks), n_calls))
  cat("Functions on the sheet:", paste(sort(named), collapse = ", "), "\n")
  if (length(not_on_sheet))
    cat("Exported but not on the sheet:", paste(not_on_sheet, collapse = ", "), "\n")
  if (length(not_exported) || length(problems)) {
    if (length(not_exported)) cat("NOT exported:", paste(not_exported, collapse = ", "), "\n")
    if (length(problems)) cat("Problems:\n", paste0("  - ", problems, "\n"))
    stop("Cheat sheet check failed.")
  }
  cat("OK: all functions are exported and all calls match their signatures.\n")
})
