# Helpers for the app tests of the variable menus in the tabs' sidebars.

# The options of the <select> with this id in a renderUI() output (or its
# HTML as text), as the values the menu sends named by the labels it shows,
# with the HTML entities read. NULL when there is no such <select>.
menu_options <- function(x, id) {
  html <- if (is.character(x)) paste(x, collapse = " ") else paste(as.character(x$html), collapse = " ")
  sel <- regmatches(html, regexpr(sprintf('(?s)<select[^>]* id="%s"[^>]*>.*?</select>', id), html,
                                  perl = TRUE))
  if (!length(sel)) return(NULL)
  opt <- regmatches(sel, gregexpr('<option value="[^"]*"( selected)?>[^<]*</option>', sel))[[1]]
  val <- sub('^<option value="([^"]*)".*$', "\\1", opt)
  lab <- sub('^.*>([^<]*)</option>$', "\\1", opt)
  unesc <- function(s) {
    for (p in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                   c("&amp;", "&"))) s <- gsub(p[1], p[2], s, fixed = TRUE)
    s
  }
  stats::setNames(unesc(val), unesc(lab))
}

# The label a Tone menu shows for a column of this type: "{type -> factor}"
# with a real arrow (U+2192), "{factor}" for a factor.
tone_label <- function(col, type) {
  sprintf("%s {%s}", col, if (type == "factor") "factor" else paste(type, "\u2192 factor"))
}

# Expect the Tone menu `id` in a rendered sidebar to tag every column of `d`
# as used as a factor (after any `lead` options, such as "(none)"), and the
# menu `plain_id` (another role's menu) to keep the plain "{type}" labels of
# the columns of one class, with no arrow.
expect_tone_menu <- function(ui, id, d, lead = character(0), plain_id = NULL) {
  opts <- menu_options(ui, id)
  testthat::expect_false(is.null(opts), info = id)
  types <- vapply(d, function(x) if (is.factor(x)) "factor" else class(x)[1], "")
  want <- c(lead, stats::setNames(names(d), mapply(tone_label, names(d), types, USE.NAMES = FALSE)))
  testthat::expect_identical(opts, want, info = id)
  if (!is.null(plain_id)) {
    plain <- menu_options(ui, plain_id)
    testthat::expect_false(is.null(plain), info = plain_id)
    one <- names(d)[vapply(d, function(x) length(class(x)) == 1, logical(1))]
    testthat::expect_identical(names(plain)[match(one, plain)],
                               sprintf("%s {%s}", one, vapply(d[one], class, "")),
                               info = plain_id)
    testthat::expect_false(any(grepl("\u2192", names(plain), fixed = TRUE)), info = plain_id)
  }
  invisible(opts)
}
