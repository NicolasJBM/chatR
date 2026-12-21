#' @name contains_fuzzy_term
#' @title Find close terms
#' @author Nicolas Mangin
#' @description Find whether a close spelling of term exists in a text.
#' @param text Character. Text in which the term might appear.
#' @param term Character. Term to be found.
#' @param threshold Double. Desired proximity of the matching.
#' @return Tibble with terms and acronyms in the selected language
#' @importFrom stringdist stringsim
#' @importFrom stringi stri_extract_all_words
#' @export

contains_fuzzy_term <- function(
    text,
    term,
    threshold = 0.90
) {
  
  # Extract words
  words <- stringi::stri_extract_all_words(
    base::tolower(text)
  )[[1]]
  
  target <- stringi::stri_extract_all_words(
    base::tolower(term)
  )[[1]]
  
  if (base::length(words) == 0 || base::length(target) == 0) {
    return(FALSE)
  }
  
  # Generate sequences of words matching the term's length
  n <- base::length(target)
  
  candidates <- base::vapply(
    base::seq_len(base::max(0, base::length(words) - n + 1)),
    function(i) {
      base::paste(words[i:(i + n - 1)], collapse = " ")
    },
    base::character(1)
  )
  
  if (base::length(candidates) == 0) {
    return(FALSE)
  }
  
  # Calculate similarity
  scores <- stringdist::stringsim(
    candidates,
    base::paste(target, collapse = " "),
    method = "jw"
  )
  
  # Return TRUE if at least one match exceeds threshold
  base::any(scores >= threshold)
}
