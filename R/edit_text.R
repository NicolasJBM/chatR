#' @name edit_text
#' @title Edit a sentence or paragraph
#' @author Nicolas Mangin
#' @description Function editing a sentence or a paragraph to improve its overall style and clarity.
#' @param text Character.Sentence or paragraph which should be corrected.
#' @param language Character. "US" or "FR".
#' @param model Character. "proofreading-fast" or "proofreading-good".
#' @return List with one entry for "corrected_text" and other entries for a complete report.
#' @importFrom dplyr filter
#' @importFrom dplyr mutate
#' @importFrom dplyr select
#' @importFrom ellmer chat_ollama
#' @importFrom ellmer type_array
#' @importFrom ellmer type_object
#' @importFrom ellmer type_string
#' @importFrom jsonlite toJSON
#' @importFrom purrr map2_lgl
#' @importFrom stringr str_detect
#' @importFrom stringr str_escape
#' @importFrom tibble tibble
#' @export


edit_text <- function(
    text,
    language = "US",
    model = "editing"
) {
  
  acronym <- NULL
  keep <- NULL
  term <- NULL
  
  # Check arguments
  language <- base::match.arg(language)

  if (!base::is.character(text) ||
      base::length(text) != 1 ||
      base::is.na(text) ||
      !base::nzchar(trimws(text))) {
    stop("text must be a non-empty character string.")
  }

  # Language name
  language_name <- if (language == "US") {
    "English"
  } else {
    "French"
  }

  # ------------------------------------------------
  # Construct instructions
  # ------------------------------------------------

  instructions <- c(

    base::paste(
      "Improve the style and clarity of the following text in",
      language_name, "."
    ),
    base::paste(
      "Do not change the meaning.",
      "Do not add facts or information.",
      "Preserve all original line breaks.",
      "Return the complete corrected text."
    )
  )

  # ------------------------------------------------
  # Construct prompt
  # ------------------------------------------------

  prompt <- base::paste0(

    "INSTRUCTIONS\n",
    base::paste(instructions, collapse = "\n"),
    "\n\n",

    "ORIGINAL TEXT\n",
    text
  )

  # ------------------------------------------------
  # Connect to local AI
  # ------------------------------------------------

  chat <- ellmer::chat_ollama(model = model)
  
  # ------------------------------------------------
  # Obtain response and return results
  # ------------------------------------------------

  base::list(
    corrected_text = chat$chat(prompt)
  )
}
