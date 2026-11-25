#' Author: Thanh Hien Bui
#'
#' Tex preprocess
#'
#' Read and preprocess a text file
#'
#' Reads a text file, converts it to lowercase, removes punctuation and
#' splits it into a vector of single words.
#'
#' @param file_path Path to a tab-delimited text file.
#' @param stopwords Character vector of punctuation marks to remove.
#'
#' @return A character vector with one word per element.
#' @export

preprocess <- function(file_path,
                       stopwords = c(".", ",", ";", ":", "!", "?")) {
  df <- suppressWarnings(
    utils::read.delim(file_path, header = FALSE, stringsAsFactors = FALSE)
  )
  text <- tolower(paste(unlist(df), collapse = " "))

  words <- text
  for (s in c(" ", stopwords)) {
    words <- unlist(strsplit(words, s, fixed = TRUE))
  }

  words[words != ""]
}
