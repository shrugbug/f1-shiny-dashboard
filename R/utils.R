safe_min <- function(x) {
  values <- x[!is.na(x)]
  if (length(values) == 0) return(NA_real_)
  min(values)
}

format_gap <- function(gap_value) {
  if (is.na(gap_value)) return("N/A")
  sprintf("%.2f", gap_value)
}
