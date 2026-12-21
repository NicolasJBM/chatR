#' @name proofread_text
#' @title Proofread a sentence or paragraph
#' @author Nicolas Mangin
#' @description Function correcting basic errors in a provided sentence or
#' @param text Character.Sentence or paragraph which should be corrected.
#' @param language Character. "US" or "FR".
#' @param definitions Tibble. Definitions as specfied in a discipline package.
#' @param model Character. "proofreading-fast" or "proofreading-good".
#' @param preserve_style Logical.
#' @param improve_style Logical.
#' @param explain Logical.
#' @param strict_terminology Logical.
#' @param report Logical.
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


proofread_text <- function(
    text,
    language = "US",
    definitions = NULL,
    model = "proofreading-fast",
    preserve_style = TRUE,
    improve_style = TRUE,
    explain = FALSE,
    strict_terminology = TRUE,
    report = FALSE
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

  if (!base::is.logical(preserve_style) ||
      base::length(preserve_style) != 1 ||
      base::is.na(preserve_style) ||
      !base::is.logical(improve_style) ||
      base::length(improve_style) != 1 ||
      base::is.na(improve_style) ||
      !base::is.logical(explain) ||
      base::length(explain) != 1 ||
      base::is.na(explain) ||
      !base::is.logical(strict_terminology) ||
      base::length(strict_terminology) != 1 ||
      base::is.na(strict_terminology)) {
    stop("The options must be TRUE or FALSE.")
  }

  # Prepare glossary
  if (base::is.null(definitions)){
    definitions <- tibble::tibble(
      id = "ID", label = "label",
      id_fr = "id_fr", label_fr  ="label_fr"
    )
  }
  
  glossary <- chatR::prepare_glossary(
    definitions = definitions,
    language = language
  ) |>
    dplyr::mutate(keep = purrr::map2_lgl(acronym, term, function(x,y,z){
      stringr::str_detect(base::tolower(z), base::paste0("\\b", stringr::str_escape(base::tolower(x)), "\\b")) |
        stringr::str_detect(base::tolower(z), base::paste0("\\b", stringr::str_escape(base::tolower(y)), "\\b"))
    }, z = text)) |>
    dplyr::mutate(keep = purrr::map2_lgl(keep, term, function(x, y, z){
      if (x){
        x
      } else {
        chatR::contains_fuzzy_term(z, y, 0.9)
      }
    }, z = text)) |>
    dplyr::filter(
      keep == TRUE
    ) |>
    dplyr::select(-keep)
  
  glossary_json <- jsonlite::toJSON(
    glossary,
    dataframe = "rows",
    auto_unbox = TRUE,
    na = "null",
    pretty = TRUE
  )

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
      "Proofread the following text in",
      language_name, "."
    ),

    if (preserve_style) {
      "Preserve the author's original writing style."
    } else {
      "You may substantially improve the writing style."
    },

    if (improve_style) {
      "Improve clarity, fluency and readability where appropriate."
    } else {
      "Make only necessary linguistic corrections."
    },

    if (strict_terminology) {
      base::paste(
        "Use the supplied glossary as the authoritative",
        "reference. Flag deviations from preferred terminology."
      )
    } else {
      base::paste(
        "Use the glossary as a reference,",
        "but allow appropriate alternatives."
      )
    },

    if (explain) {
      base::paste(
        "Explain the corrections and stylistic changes.",
        "Distinguish necessary corrections from optional improvements."
      )
    } else {
      "Keep explanations brief."
    },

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

    "TERMINOLOGY GLOSSARY\n",
    glossary_json,
    "\n\n",

    "ORIGINAL TEXT\n",
    text
  )

  # ------------------------------------------------
  # Connect to local AI
  # ------------------------------------------------

  chat <- ellmer::chat_ollama(model = model)

  # ------------------------------------------------
  # Define expected structured response
  # ------------------------------------------------

  response_type <- ellmer::type_object(

    corrected_text = ellmer::type_string(
      description = "The complete corrected text."
    ),

    changes = ellmer::type_array(
      ellmer::type_object(

        category = ellmer::type_string(
          description = paste(
            "Type of change:",
            "spelling, grammar, punctuation,",
            "style or terminology."
          )
        ),

        original = ellmer::type_string(
          description = "Original expression."
        ),

        revised = ellmer::type_string(
          description = "Corrected expression."
        ),

        explanation = ellmer::type_string(
          description = "Reason for the change."
        )
      ),
      description = "List of corrections and improvements."
    ),

    terminology_issues = ellmer::type_array(
      ellmer::type_object(

        original_term = ellmer::type_string(),

        preferred_term = ellmer::type_string(),

        reason = ellmer::type_string()
      ),
      description = "Terminology inconsistencies."
    )
  )

  # ------------------------------------------------
  # Obtain structured response and return results
  # ------------------------------------------------

  if (report){
    result <- chat$chat_structured(
      prompt,
      type = response_type
    )
    return(
      base::list(
        language = language,
        original_text = text,
        corrected_text = result$corrected_text,
        changes = result$changes,
        terminology_issues = result$terminology_issues,
        glossary_used = glossary
      )
    )
  } else {
    base::list(
      corrected_text = chat$chat(prompt)
    )
  }
}
