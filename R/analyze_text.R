#' @name analyze_text
#' @title Analyze a sentence or paragraph
#' @author Nicolas Mangin
#' @description Function Analyzing.
#' @param text Character.Sentence or paragraph which should be corrected.
#' @param task Character. "Investigate", "Correct", "Support", "Challenge", or "Extend".
#' @return Character. AI answer as Rmd output.
#' @importFrom ellmer chat_ollama
#' @export


analyze_text <- function(text, task){
  
  if (task == "Correct") {
    
    chat <- ellmer::chat_ollama(model = "correcting")
    
    instructions <- base::paste0(
      "Please scrutinize the following passage and suggests corrections to address its flaws:\n\n",
      text
    )
    
  } else if (task == "Support") {
    
    chat <- ellmer::chat_ollama(model = "supporting")
    
    instructions <- base::paste0(
      "Please suggests improvements and complements to strengthen the thesis defended in the following passage:\n\n",
      text
    )
    
  } else if (task == "Challenge") {
    
    chat <- ellmer::chat_ollama(model = "challenging")
    
    instructions <- base::paste0(
      "Please challenge the following passage, expose and exploit its weaknesses and shortcomings to defend a different thesis:\n\n",
      text
    )
    
  } else if (task == "Extend") {
    
    chat <- ellmer::chat_ollama(model = "extending")
    
    instructions <- base::paste0(
      "Please suggests additional themes, topics, or readings to dive deeper into the ideas addressed in the following passage:\n\n",
      text
    )
    
  } else {
    
    chat <- ellmer::chat_ollama(model = "investigating")
    
    instructions <- base::paste0(
      "Please answer the following question:\n\n",
      text
    )
    
  }
  
  chat$chat(instructions)
}
