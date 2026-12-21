#' @name prepare_glossary
#' @title Format a glossary to be used for proof reading.
#' @author Nicolas Mangin
#' @description Create a glossary serving as a basis for proofreading.
#' @param definitions Tibble. Definitions as specfied in a discipline package.
#' @param language Character. "US" or "FR".
#' @return Tibble with terms and acronyms in the selected language
#' @export


prepare_glossary <- function(definitions, language = "US") {
  
  required_columns <- c(
    "id", "label",
    "id_fr", "label_fr"
  )
  
  missing_columns <- base::setdiff(
    required_columns,
    base::names(definitions)
  )
  
  if (base::length(missing_columns) > 0) {
    stop(
      "Missing columns: ",
      base::paste(missing_columns, collapse = ", ")
    )
  }
  
  if (language == "US") {
    
    glossary <- base::data.frame(
      acronym = definitions$id,
      term = definitions$label
    )
    
  } else {
    
    glossary <- base::data.frame(
      acronym = definitions$id_fr,
      term = definitions$label_fr
    )
  }
  
  # Convert values to character
  glossary[] <- base::lapply(
    glossary,
    base::as.character
  )
  
  # Replace missing values with empty strings
  glossary[] <- base::lapply(
    glossary,
    function(x) {
      x[base::is.na(x)] <- ""
      base::trimws(x)
    }
  )
  
  # Remove completely empty rows
  keep <- base::apply(
    glossary,
    1,
    function(x) base::any(base::nzchar(x))
  )
  
  glossary <- glossary[keep, , drop = FALSE]
  
  base::rownames(glossary) <- NULL
  
  glossary
}

