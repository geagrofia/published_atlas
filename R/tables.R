# wrap_table(): split a long table into n side-by-side blocks ----------------
# df        data frame (e.g. the fill column and the description column)
# n_blocks  how many column groups to place across the page
# gap       TRUE = narrow empty spacer column between blocks

wrap_table <- function(df, n_blocks = 2, gap = TRUE) {
  df[] <- lapply(df, as.character)
  per  <- ceiling(nrow(df) / n_blocks)
  pad  <- per * n_blocks - nrow(df)
  
  if (pad > 0) {                                   # pad the last block with blanks
    blank <- as.data.frame(matrix("", pad, ncol(df)))
    names(blank) <- names(df)
    df <- rbind(df, blank)
  }
  
  blocks <- split(df, rep(seq_len(n_blocks), each = per))
  out <- NULL
  for (b in blocks) {
    rownames(b) <- NULL
    if (is.null(out)) {
      out <- b
    } else {
      if (gap) out <- cbind(out, setNames(data.frame(rep("", per)), ""))
      out <- cbind(out, b)
    }
  }
  out
}

# wrap_names(): header labels for a wrapped table ---------------------------
# labels    labels for the columns of ONE block, e.g. c("Class", "Description")
wrap_names <- function(labels, n_blocks = 2, gap = TRUE) {
  if (gap) head(rep(c(labels, ""), n_blocks), -1) else rep(labels, n_blocks)
}


# wrap_kable(): a long table wrapped into n side-by-side blocks, ready to print ---
# df           data frame (e.g. class column + description column)
# n_blocks     number of column groups across the page
# labels       header labels for ONE block, e.g. c("Class", "Description")
# weights      relative widths of the columns within a block, e.g. c(1, 3)
# total_width  total table width in cm (A4 with 20 mm margins gives about 17)
# gap_width    width of each spacer column in cm
# col_pad      LaTeX padding per column in cm (0.42 with the default \tabcolsep of 6pt;
#              use 0.28 if you set \tabcolsep to 4pt in preamble.tex)
# font_size    table font size in pt
# ...          passed to knitr::kable()

wrap_kable <- function(df,
                       n_blocks = 2,
                       labels = names(df),
                       weights = NULL,
                       total_width = 16,
                       gap_width = 0.3,
                       col_pad = 0.42,
                       font_size = 8,
                       ...) {
  
  n_cols <- ncol(df)
  if (length(labels) != n_cols) {
    stop("`labels` needs one entry per column of `df` (", n_cols, ").", call. = FALSE)
  }
  if (is.null(weights)) weights <- rep(1, n_cols)
  if (length(weights) != n_cols) {
    stop("`weights` needs one entry per column of `df` (", n_cols, ").", call. = FALSE)
  }
  
  tab <- wrap_table(df, n_blocks = n_blocks, gap = TRUE)
  
  # width available for the data columns once padding and spacers are taken out
  n_total <- ncol(tab)
  avail <- total_width - n_total * col_pad - (n_blocks - 1) * gap_width
  if (avail <= 0) {
    stop("Too many blocks for `total_width`: reduce `n_blocks` or increase `total_width`.",
         call. = FALSE)
  }
  col_w <- (avail / n_blocks) * weights / sum(weights)
  
  # width of every column in the wrapped table, in order
  widths <- unlist(lapply(seq_len(n_blocks), function(b) {
    c(col_w, if (b < n_blocks) gap_width)
  }))
  
  k <- knitr::kable(tab, booktabs = TRUE, row.names = FALSE,
                    col.names = wrap_names(labels, n_blocks = n_blocks, gap = TRUE), ...)
  k <- kableExtra::kable_styling(k, font_size = font_size)
  for (i in seq_along(widths)) {
    k <- kableExtra::column_spec(k, i, width = paste0(round(widths[i], 2), "cm"))
  }
  k
}