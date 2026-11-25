#' Author: Thanh Hien Bui
#'
#' Count how many words match the defined word list
#'
#' Compares each word to a lexicon. A trailing "*" matches any suffix
#' ("nause*" matches "nauseous"); a leading "*" matches any prefix
#' ("*ache" matches "headache").
#'
#' @param words Character vector of words, e.g. from [preprocess()].
#' @param lexicon Character vector of words or patterns, optionally with "*".
#'
#' @return Integer: the number of words that match at least one entry.
#' @export

count_matches <- function(words, lexicon) {
  n <- 0L
  for (w in words) {
    for (pattern in lexicon) {
      if (endsWith(pattern, "*")) {
        hit <- startsWith(w, sub("*", "", pattern, fixed = TRUE))
      } else if (startsWith(pattern, "*")) {
        hit <- endsWith(w, sub("*", "", pattern, fixed = TRUE))
      } else {
        hit <- (w == pattern)
      }
      if (hit) {
        n <- n + 1L
        break
      }
    }
  }
  n
}
