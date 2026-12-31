


grade_answer <- function(
    student_text,
    rubric,
    language = "US",
    model = "grading",
    base_url = "http://localhost:11434"
) {
  
  # 1. Validate inputs ----
  
  required_cols <- c("letter", "proposition", "scale", "explanation","correct")
  
  missing_cols <- base::setdiff(required_cols, base::names(rubric))
  
  if (base::length(missing_cols) > 0) {
    stop("Missing rubric columns: ",
         base::paste(missing_cols, collapse = ", "))
  }
  
  rubric <- base::as.data.frame(rubric[, required_cols])
  
  if (base::length(student_text) != 1 ||
      base::is.na(student_text) ||
      !base::nzchar(base::trimws(student_text))) {
    stop("student_text must contain one non-empty text.")
  }
  
  if (base::anyDuplicated(rubric$letter)) {
    stop("Each rubric letter must have a unique identifier.")
  }
  
  if (base::anyNA(rubric[, required_cols])) {
    stop("The rubric must not contain missing values.")
  }
  
  if (!base::all(rubric$correct %in% c(0, 1))) {
    stop("correct must contain only 0 or 1.")
  }
  
  if (!base::all(rubric$scale %in%
           c("logical", "percentage", "qualitative"))) {
    stop("Invalid grading scale.")
  }
  
  # 2. Prepare rubric ----
  
  rubric_json <- jsonlite::toJSON(
    rubric,
    dataframe = "rows",
    auto_unbox = TRUE,
    pretty = TRUE
  )
  
  # 2. Prepare language ----
  
  # Language name
  language_name <- if (language == "US") {
    "English"
  } else {
    "French"
  }
  
  language_instruction <- paste0(
    "LANGUAGE INSTRUCTIONS:\n",
    "The student's answer and the grading rubric are written in ",
    language, ".\n",
    "Understand and evaluate the answer in its original language.\n",
    "Write all justifications in ", language, ".\n",
    "Preserve the original criterion identifiers exactly.\n",
    "Do not translate the student's answer or the rubric.\n"
  )
  
  # 3. Prepare the prompt ----
  
  prompt <- paste0(
    language_instruction,
    "Evaluate the following student's answer using ",
    "the supplied grading rubric.\n\n",
    
    "RUBRIC:\n",
    rubric_json,
    
    "\n\nSTUDENT'S ANSWER:\n",
    student_text,
    
    "\n\nAssess every criterion independently. ",
    "Return exactly one result for each rubric letter."
  )
  
  # 4. Define the expected output structure ----
  
  output_type <- ellmer::type_array(
    ellmer::type_object(
      letter = ellmer::type_string(
        "Original criterion identifier."
      ),
      grade = ellmer::type_number(
        "Numerical grade respecting the criterion scale."
      ),
      justification = ellmer::type_string(
        "Evidence-based explanation of the assigned grade."
      )
    )
  )
  
  # 5. Connect to Ollama ----
  
  chat <- ellmer::chat_ollama(
    model = model,
    base_url = base_url,
    params = ellmer::params(
      temperature = 0,
      max_tokens = 16384
    ),
    api_args = base::list(
      options = base::list(num_ctx = 16384),
      think = FALSE
    )
  )
  
  # 6. Obtain structured grading results ----
  
  result <- chat$chat_structured(
    prompt,
    type = output_type,
    echo = "none"
  )
  
  result <- base::as.data.frame(result)
  
  # 7. Validate the returned results ----
  
  if (base::anyDuplicated(result$letter)) {
    stop("The model returned duplicate rubric letters.")
  }
  
  if (!base::setequal(result$letter, rubric$letter)) {
    stop(
      "The model did not return exactly the expected rubric letters."
    )
  }
  
  result <- result[
    base::match(rubric$letter, result$letter),
    c("letter", "grade", "justification")
  ]
  
  # Check the permitted grade for each scale
  
  for (i in base::seq_len(base::nrow(rubric))) {
    
    g <- result$grade[i]
    s <- rubric$scale[i]
    
    valid <- switch(
      s,
      logical = g %in% c(0, 1),
      percentage = g >= 0 && g <= 1,
      qualitative = g %in% c(-0.5, 0, 0.5, 1)
    )
    
    if (!base::isTRUE(valid)) {
      stop(
        "Invalid grade for letter: ",
        rubric$letter[i],
        ". Returned grade: ",
        g
      )
    }
  }
  
  # 8. Return results ----
  
  tibble::as_tibble(result)
}
