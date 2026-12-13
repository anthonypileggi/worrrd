#' Prepare a word(s)
#' @param x word list (character/vector)
prepare_words <- function(x) {
  x <- stringr::str_replace_all(toupper(x), " |'|\\.", "")
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x
}
