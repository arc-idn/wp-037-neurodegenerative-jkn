# Step 7. House look of the exhibits: a chart has no title, subtitle or source line of its own (the caption in the text carries all three), and a table has
# no header or source note of its own. Reads nothing; defines the helpers used by the chunks of the Results.

# ---- a chart has no title, subtitle or source line of its own: the caption in the text carries all three ----------------------------
# (the x and y labels are set with ggplot2::labs(), which keeps them; panel titles are set with ggtitle())
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

# ---- display labels: the en dash of a label (18-39) is shown as a hyphen; the companion csv files keep the labels of the earlier edition -------------
relab <- function(d) { d[] <- lapply(d, function(x) if (is.factor(x)) { levels(x) <- gsub("\u2013", "-", levels(x)); x } else if (is.character(x)) gsub("\u2013", "-", x) else x); d }

# ---- one table of the paper: a gt table in the ARC style without header or source note (the caption and the source line in the text carry both) -------
showtab <- function(df, name = NULL, dec = 0, cols = NULL, lab = NULL) {
  if (!is.null(name)) addXL(name, df)
  df <- relab(as.data.frame(df))
  g <- gt::gt(df)
  num <- if (is.null(cols)) names(df)[vapply(df, is.numeric, logical(1))] else cols
  if (length(num)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(num), decimals = dec, use_seps = TRUE)
  if (!is.null(lab)) g <- g |> gt::cols_label(.list = as.list(lab))
  gt_arc(g)
}
pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
