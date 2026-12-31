#' @name augment_text
#' @title Rewrite a sentence or paragraph
#' @author Nicolas Mangin
#' @description Function rewriting a text following artistic stylistic guidelines
#' @param text Character.Sentence or paragraph which should be corrected.
#' @param intensity Character. "moderate", "restrained", "bold"
#' @param style Character. "auto", "literary", "poetic", "philosophical", "academic", "narrative", "eloquent", "humorous".
#' @param explain Logical.
#' @param output Character. "json","markdown","xml"
#' @return List with one entry for "corrected_text" and other entries for a complete report.
#' @importFrom dplyr across
#' @importFrom dplyr mutate
#' @importFrom dplyr where
#' @importFrom ellmer chat_ollama
#' @importFrom ellmer params
#' @importFrom jsonlite fromJSON
#' @importFrom knitr knit2html
#' @importFrom purrr map_dfr
#' @importFrom stringr str_remove_all
#' @importFrom stringr str_replace_all
#' @importFrom stringr str_squish
#' @importFrom stringr str_trim
#' @importFrom tibble tibble
#' @importFrom xml2 read_xml
#' @importFrom xml2 xml_find_all
#' @importFrom xml2 xml_find_first
#' @importFrom xml2 xml_text
#' @export

augment_text <- function(
  text,
  intensity = c("restrained", "moderate", "bold"),
  style = c("literary", "poetic", "philosophical", "academic", "narrative", "eloquent", "humorous"),
  explain = FALSE,
  output = c("json","markdown","xml")
){
  
  # Validate inputs
  if (!base::is.character(text) || base::length(text) != 1L ||
      base::is.na(text) || !base::nzchar(base::trimws(text))) {
    stop("'text' must be a non-empty character string.")
  }
  
  intensity <- base::match.arg(intensity)
  style <- base::match.arg(style)
  output <- base::match.arg(output)
  
  if (!base::is.logical(explain) || base::length(explain) != 1L ||
      base::is.na(explain)) {
    stop("'explain' must be TRUE or FALSE.")
  }
  
  # Define stylistic intensity
  intensity_instructions <- switch(
    intensity,
    
    restrained = base::paste(
      "Make subtle stylistic improvements.",
      "Focus on vocabulary, precision, elegance and rhythm.",
      "Preserve the original structure wherever possible.",
      "Avoid conspicuous literary ornamentation."
    ),
    
    moderate = base::paste(
      "Make the text noticeably more expressive and memorable.",
      "Use carefully selected imagery, metaphors, rhetorical contrasts",
      "and variations in rhythm and sentence structure.",
      "Maintain a balance between elegance and literary richness."
    ),
    
    bold = base::paste(
      "Give the text a pronounced literary transformation.",
      "Use striking imagery, original metaphors, expressive rhythm,",
      "rhetorical patterns and imaginative formulations.",
      "Allow considerable stylistic freedom while preserving the",
      "essential meaning and scope of the original text."
    )
  )
  
  # Define literary style
  style_instructions <- switch(
    style,
    
    auto = base::paste(
      "Infer the most appropriate literary style from the original text.",
      "Consider its subject, purpose, tone, audience and register.",
      "Choose the style that best enhances its expressive potential."
    ),
    
    literary = base::paste(
      "Adopt an accomplished literary prose style.",
      "Prioritise elegance, evocative imagery, nuanced expression",
      "and carefully crafted sentences."
    ),
    
    poetic = base::paste(
      "Adopt a poetic and evocative style.",
      "Prioritise imagery, musicality, rhythm, symbolism,",
      "sensory language and emotional resonance.",
      "Poetic expression should not necessarily involve rhyme or verse."
    ),
    
    philosophical = base::paste(
      "Adopt a philosophical and contemplative style.",
      "Prioritise conceptual depth, precision, reflection,",
      "paradox, antithesis and memorable aphoristic formulations."
    ),
    
    academic = base::paste(
      "Adopt an intellectually sophisticated academic style.",
      "Prioritise conceptual precision, clarity, coherence and elegance.",
      "Use rhetorical devices discreetly, without compromising",
      "rigour, objectivity or academic credibility."
    ),
    
    narrative = base::paste(
      "Adopt a narrative and storytelling-oriented style.",
      "Prioritise vivid imagery, atmosphere, rhythm,",
      "descriptive detail and a sense of progression."
    ),
    
    eloquent = base::paste(
      "Adopt an eloquent and rhetorically powerful style.",
      "Prioritise persuasive expression, parallelism, antithesis,",
      "balanced sentences and memorable formulations."
    ),
    
    humorous = base::paste(
      "Adopt a witty, playful and humorous style.",
      "Use irony, wordplay, puns, satire, incongruity and",
      "unexpected turns of phrase where appropriate.",
      "Avoid forcing humour when it does not suit the subject."
    )
  )
  
  # Common instructions
  instructions <- base::paste(
    "Transform the following text into more expressive, elegant",
    "and memorable prose.",
    "",
    "STYLISTIC INTENSITY:",
    base::toupper(intensity),
    "",
    intensity_instructions,
    "",
    "LITERARY STYLE:",
    base::toupper(style),
    "",
    style_instructions,
    "",
    "GENERAL REQUIREMENTS:",
    "- Preserve the original meaning, claim, scope and intention.",
    "- Do not introduce new facts, arguments or implications.",
    "- Preserve important nuances and qualifications.",
    "- Preserve the original language and intended register,",
    "  except where the requested style requires appropriate",
    "  stylistic adjustments.",
    "- Use literary and rhetorical techniques selectively.",
    "- Avoid excessive ornamentation and unnecessary verbosity.",
    "- Ensure natural flow, coherence and stylistic consistency."
  )
  
  # Output instructions
  if (explain) {
    
    if (output == "markdown"){
      output_instructions <- base::paste(
        'OUTPUT REQUIREMENTS:',
        '- Return only Markdown.',
        '- Do not use an outer Markdown code fence.',
        '- Preserve the original text exactly.',
        '- Include the complete rewritten text.',
        "- Identify only techniques actually used in the rewritten text.",
        "- Provide one entry per distinct technique or meaningful use.",
        "- Give accurate and concise definitions.",
        "- Quote the exact corresponding passage from corrected_text.",
        "- Explain the stylistic purpose and contribution of each technique.",
        "- Do not invent techniques or identify ordinary wording as a",
        "  literary device without sufficient justification.",
        "- Do not include any additional fields."
      )
    } else if (output == "xml"){
      output_instructions <- base::paste(
        'OUTPUT REQUIREMENTS:',
        '- Return only valid XML.',
        '- Do not use Markdown code fences.',
        '- Preserve the original text exactly.',
        '- Include the complete corrected text.',
        "- Identify only techniques actually used in the rewritten text.",
        "- Provide one entry per distinct technique or meaningful use.",
        "- Give accurate and concise definitions.",
        "- Quote the exact corresponding passage from corrected_text.",
        "- Explain the stylistic purpose and contribution of each technique.",
        "- Do not invent techniques or identify ordinary wording as a",
        "  literary device without sufficient justification.",
        "- If no identifiable literary technique was used, return an",
        "  empty literary_techniques array.",
        "- Ensure that the XML is syntactically valid and has the following structure.",
        "  in literary_techniques: technique, definition, passage, justification",
        "- Do not include any additional fields."
      )
    } else {
      output_instructions <- base::paste(
        
        "OUTPUT FORMAT:",
        "",
        "Return a valid JSON object, without Markdown fences or",
        "additional commentary, using exactly the following structure:",
        "",
        "{",
        '  "original_text": "The original text, unchanged.",',
        '  "corrected_text": "The complete rewritten text.",',
        '  "literary_techniques": [',
        "    {",
        '      "technique": "Name of the literary technique.",',
        '      "definition": "A concise definition of the technique.",',
        '      "passage": "The exact passage in the rewritten text",',
        '      "justification": "Why this technique was used and how',
        '                       it contributes to the text."',
        "    }",
        "  ]",
        "}",
        "",
        "EXPLANATION REQUIREMENTS:",
        "- Identify only techniques actually used in the rewritten text.",
        "- Provide one entry per distinct technique or meaningful use.",
        "- Give accurate and concise definitions.",
        "- Quote the exact corresponding passage from corrected_text.",
        "- Explain the stylistic purpose and contribution of each technique.",
        "- Do not invent techniques or identify ordinary wording as a",
        "  literary device without sufficient justification.",
        "- If no identifiable literary technique was used, return an",
        "  empty literary_techniques array.",
        "- Ensure that the JSON is syntactically valid.",
        "- Do not include any additional fields."
      )
    }
    
    
  } else {
    
    output_instructions <- base::paste(
      "OUTPUT FORMAT:",
      "Return only the rewritten text.",
      "Do not include explanations, headings, commentary or quotation marks."
    )
  }
  
  # Assemble final prompt
  instructions <- base::paste(
    instructions,
    "",
    output_instructions,
    "",
    "ORIGINAL TEXT:",
    "<<<",
    text,
    ">>>",
    sep = "\n"
  )
  
  chat <- ellmer::chat_ollama(
    model = "styling",
    params = ellmer::params(
    #  temperature = 0.9,
    #  num_ctx = 32768,
    #  num_predict = 8192,
      max_tokens = 8192
    )
  )
  
  answer <- chat$chat(instructions)
  
  if (explain){
    if (output == "markdown"){
      
      knitr::knit2html(text = answer, quiet = TRUE, template = FALSE)
      
    } else if (output == "xml"){
      
      # Parse XML
      doc <- answer |>
        base::as.character() |>
        stringr::str_remove_all("```xml|```") |>
        stringr::str_trim() |>
        xml2::read_xml()
      
      # Extract text fields
      original_text <- xml2::xml_text(
        xml2::xml_find_first(doc, "/root/original_text")
      )
      
      corrected_text <- xml2::xml_text(
        xml2::xml_find_first(doc, "/root/corrected_text")
      )
      
      # Extract literary techniques
      techniques <- xml2::xml_find_all(
        doc,
        "/root/literary_techniques/technique"
      )
      
      literary_techniques <- purrr::map_dfr(techniques, function(x) {
        
        tibble::tibble(
          technique = xml2::xml_text(xml2::xml_find_first(x, "name")),
          definition = xml2::xml_text(xml2::xml_find_first(x, "definition")),
          passage = xml2::xml_text(xml2::xml_find_first(x, "passage")),
          justification = xml2::xml_text(xml2::xml_find_first(x, "justification"))
        )
        
      })
      
      # Clean whitespace and line breaks
      literary_techniques <- literary_techniques |>
        dplyr::mutate(dplyr::across(dplyr::where(is.character), stringr::str_squish))
      
      # Return structured list
      base::list(
        original_text = stringr::str_squish(original_text),
        corrected_text = stringr::str_squish(corrected_text),
        literary_techniques = literary_techniques
      )
      
    } else {
      jsonlite::fromJSON(answer)
    }
  } else {
    base::list(corrected_text = answer)
  }
}
