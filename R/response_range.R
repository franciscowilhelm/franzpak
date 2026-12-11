# Response range for reversing items, shared by scoreItemsMulti() and
# scoreItemsMultiFast().
#
# psych reverses items as min + max - response. If min or max is not supplied, it
# silently uses the observed range, which gives wrong scores if an endpoint of the
# response scale was never chosen. These helpers do the same, but let the caller
# warn about it and name the range used.

# Fill in min and max from the data if they are missing from `args`.
# Returns the completed `args` and `observed`: the range as text named by scale, e.g.
# c(cse = "1 to 4"), or NULL if it did not have to be taken from the data.
#' @noRd
.fill_response_range <- function(items, args, scale_name) {
  if (!is.null(args[["min"]]) && !is.null(args[["max"]])) {
    return(list(args = args, observed = NULL))
  }
  # unclass() because as.numeric() fails on labelled SPSS columns (haven_labelled)
  values <- unlist(lapply(items, function(x) as.numeric(unclass(x))), use.names = FALSE)
  if (all(is.na(values))) {
    return(list(args = args, observed = NULL)) # nothing to score or reverse
  }
  if (is.null(args[["min"]])) args$min <- min(values, na.rm = TRUE)
  if (is.null(args[["max"]])) args$max <- max(values, na.rm = TRUE)
  observed <- paste(format(args$min, digits = 4), "to", format(args$max, digits = 4))
  names(observed) <- scale_name
  list(args = args, observed = observed)
}

# One warning for all scales; `observed` is a character vector of ranges named by
# scale. Does nothing if it is empty.
#' @noRd
.warn_observed_range <- function(observed) {
  if (length(observed) == 0) return(invisible(NULL))
  warning(
    "`min` and/or `max` not provided. Reversed items were recoded using the range observed in the data: ",
    paste0(names(observed), " (", observed, ")", collapse = ", "),
    ".\nScores are wrong if this is not the full response range. Please provide `min` and `max`, ",
    "e.g. `min = 1, max = 5`. If reversed items differ in their response range, score those scales ",
    "in separate calls.",
    call. = FALSE
  )
}
