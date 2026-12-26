# Internal helper for the Cate-Nelson plots.
# Returns one style value for each type of quadrant: "negative" (I and III) and "positive" (II and IV).
# A single value is used for both. Two values are taken in that order, unless they are named.
quadrant_style <- function(value, arg) {
  if (!(length(value) %in% 1:2)) {
    stop("`", arg, "` must have one value, or two values: one for the points in the error quadrants ",
         "(I and III) and one for the points in quadrants II and IV.", call. = FALSE)
  }
  types <- c("negative", "positive")
  if (length(value) == 2 && setequal(names(value), types)) {
    return(value[types])
  }
  stats::setNames(rep_len(unname(value), 2), types)
}
