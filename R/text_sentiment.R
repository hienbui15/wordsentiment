#' Author: Thanh Hien Bui
#'
#' Summarise the sentiment of a text file
#'
#' Matches the words of a text against a positive and a negative lexicon and
#' returns the counts, their ratio and an overall verdict.
#'
#' @param file_path Path to the text file.
#' @param positive Character vector of positive words (wildcards allowed).
#' @param negative Character vector of negative words (wildcards allowed).
#'
#' @return A list with `n_positive`, `n_negative`, `ratio` (positive divided
#'   by negative, `Inf` if there are no negative words) and `verdict`
#'   ("positive", "negative" or "neutral").
#' @export

sentiment <- function(file_path,
                      positive = positive_words,
                      negative = negative_words) {
  words <- preprocess(file_path)
  n_pos <- count_matches(words, positive)
  n_neg <- count_matches(words, negative)
  ratio <- if (n_neg == 0) Inf else n_pos / n_neg
  verdict <- if (n_pos > n_neg) {
    "positive"
  } else if (n_neg > n_pos) {
    "negative"
  } else {
    "neutral"
  }
  list(n_positive = n_pos,
       n_negative = n_neg,
       ratio = ratio,
       verdict = verdict)
}
