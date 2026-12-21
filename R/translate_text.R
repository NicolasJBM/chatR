#' @name translate_text
#' @title Translate a sentence or paragraph between english and French
#' @author Nicolas Mangin
#' @description Function translating.
#' @param text Character.Sentence or paragraph which should be corrected.
#' @param from Character. Source language (US).
#' @param to Character. Destination langage (FR).
#' @param definitions Tibble. Definitions as specfied in a discipline package.
#' @param model Character. "proofreading-fast" or "proofreading-good".
#' @param strict_terminology Logical.
#' @return List with one entry for "corrected_text" and other entries for a complete report.
#' @importFrom dplyr rename
#' @importFrom ellmer chat_ollama
#' @importFrom stringi stri_detect_regex
#' @importFrom stringi stri_opts_regex
#' @importFrom tibble tibble
#' @export



translate_text <- function(
    text,
    from = "US",
    to = "FR",
    definitions = NULL,
    model = "translating",
    strict_terminology = TRUE
) {

  id <- NULL
  id_fr <- NULL
  label <- NULL
  label_fr <- NULL
  
  # 1. Check input ----

  if (!base::is.character(text) || base::length(text) != 1 || base::is.na(text)) {
    stop("text must be a single, non-missing character string.")
  }

  if (base::is.null(definitions)) {
    definitions <- tibble::tibble(
      id = base::character(0),
      label = base::character(0),
      id_fr = base::character(0),
      label_fr = base::character(0)
    )
  }
  
  if (base::nchar(base::trimws(text)) == 0) {
    return("")
  }

  to_language_name <- if (to == "US") {
    "English"
  } else {
    "French"
  }
  
  from_language_name <- if (from == "US") {
    "English"
  } else {
    "French"
  }
  
  
  
  # 2. Prepare terminology glossary ----

  definitions <- base::as.data.frame(definitions)

  required_columns <- c("id", "label", "id_fr", "label_fr")

  missing_columns <- base::setdiff(
    required_columns,
    base::names(definitions)
  )

  if (base::length(missing_columns) > 0) {
    stop(
      "Missing columns in definitions: ",
      base::paste(missing_columns, collapse = ", ")
    )
  }

  # Convert columns to character
  definitions[required_columns] <- base::lapply(
    definitions[required_columns],
    as.character
  )

  if (from == "US"){
    definitions <- dplyr::rename(
      definitions,
      id_from = id, label_from = label,
      id_to = id_fr, label_to = label_fr
    )
  } else {
    definitions <- dplyr::rename(
      definitions,
      id_from = id_fr, label_from = label_fr,
      id_to = id, label_to = label
    )
  }
  
  # Helper: check whether a literal term occurs in the text
  contains_term <- function(term) {

    if (base::is.na(term) || !base::nzchar(base::trimws(term))) {
      return(FALSE)
    }

    # Escape regex metacharacters
    escaped_term <- base::gsub(
      "([][{}()+*^$|\\\\?.])",
      "\\\\\\1",
      term
    )

    # Define whole-word boundaries
    pattern <- base::paste0(
      "(?<![\\p{L}\\p{N}_])",
      escaped_term,
      "(?![\\p{L}\\p{N}_])"
    )

    x <- stringi::stri_detect_regex(
      text,
      pattern,
      opts_regex = stringi::stri_opts_regex(
        case_insensitive = TRUE
      )
    )
    
    y <- chatR::contains_fuzzy_term(text, term, 0.9)
    
    base::any(x,y)
  }
  
  
  
  # 3. Identify relevant acronyms ----

  acronym_matches <- base::vapply(
    definitions$id_from,
    contains_term,
    base::logical(1)
  )

  acronym_glossary <- definitions[
    acronym_matches &
      !base::is.na(definitions$id_to) &
      base::nzchar(base::trimws(definitions$id_to)),
    c("id_to", "id_from"),
    drop = FALSE
  ]

  # 4. Identify relevant English terms ----

  term_matches <- base::vapply(
    definitions$label_from,
    contains_term,
    base::logical(1)
  )

  term_glossary <- definitions[
    term_matches &
      !base::is.na(definitions$label_to) &
      base::nzchar(base::trimws(definitions$label_to)),
    c("label_from", "label_to"),
    drop = FALSE
  ]

  # Remove duplicate correspondences
  acronym_glossary <- base::unique(acronym_glossary)
  term_glossary <- base::unique(term_glossary)

  # 5. Format glossary for the prompt ----

  glossary_lines <- c()

  if (base::nrow(acronym_glossary) > 0) {

    glossary_lines <- c(
      glossary_lines,
      "ACRONYM CORRESPONDENCES:"
    )

    glossary_lines <- c(
      glossary_lines,
      base::paste0(
        acronym_glossary$id_from,
        " = ",
        acronym_glossary$id_to
      )
    )
  }

  if (base::nrow(term_glossary) > 0) {

    glossary_lines <- c(
      glossary_lines,
      "TERMINOLOGY CORRESPONDENCES:"
    )

    glossary_lines <- c(
      glossary_lines,
      base::paste0(
        term_glossary$label_from,
        " = ",
        term_glossary$label_to
      )
    )
  }

  if (base::length(glossary_lines) == 0) {
    glossary_lines <- "No specific glossary entries apply."
  }

  glossary_text <- base::paste(
    glossary_lines,
    collapse = "\n"
  )


  # 6. Build TranslateGemma prompt ----

  terminology_instruction <- if (strict_terminology) {

    base::paste(
      "The following terminology glossary is authoritative.",
      "Use the specified ", to_language_name, " equivalents whenever applicable.",
      "Do not substitute alternative translations.",
      "Preserve the original acronyms unless a ", to_language_name, " equivalent",
      "is explicitly provided."
    )

  } else {

    base::paste(
      "Use the following terminology glossary as a preferred",
      "reference. Alternative translations are acceptable when",
      "required by the context."
    )
  }

  prompt <- base::paste0(
    base::paste0(
      "You are a professional ",
      from_language_name, " (", base::tolower(from),") to ",
      to_language_name, " (", base::tolower(to),") "
    ),
    "translator. Your goal is to accurately convey the meaning ",
    base::paste0("and nuances of the original ", from_language_name, " text while adhering "),
    base::paste0("to ", to_language_name, " grammar, vocabulary, and cultural conventions.\n\n"),

    "Translation requirements:\n",
    "- Preserve the original meaning and all relevant details.\n",
    "- Preserve figures, formulas, examples and references.\n",
    "- Preserve headings, paragraphs and logical structure.\n",
    "- Use natural, fluent and academically appropriate ", to_language_name, ".\n",
    "- Use terminology consistently throughout the translation.\n\n",

    "Terminology instructions:\n",
    terminology_instruction,
    "\n\n",

    "TERMINOLOGY GLOSSARY:\n",
    glossary_text,
    "\n\n",

    "Produce only the ", to_language_name, " translation, without explanations ",
    "Preserve line breaks.",
    base::paste0("or commentary. Please translate the following ", from_language_name, " "),
    base::paste0("text into ", to_language_name, ":\n\n"),

    text
  )


  # 7. Call Ollama ----

  chat <- ellmer::chat_ollama(
    model = model,
    api_args = base::list(keep_alive = "5m")
  )

  translation <- chat$chat(prompt)

  text <- # 8. Return translation ----

  return(base::trimws(translation))
}
