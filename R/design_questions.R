#' @name design_questions
#' @title Design questions
#' @author Nicolas Mangin
#' @description Function designing questions.
#' @param outcome Character vector. LEarning outcome(s)
#' @param level Character. "Remember", "Understand", "Apply", "Analyze", "Synthesize", "Evaluate" , or "Create"
#' @param type Character. "Statements","Alternatives","Computation","Essay", "Problem"
#' @param number Integer. Number of questions.
#' @param duration Integer. Number of minutes it should take the student.
#' @param difficulty Character. "low","moderate","high".
#' @param constraints Character. Additional instructions to be passed to the agent.
#' @param model Character. "creating".
#' @return List with one entry for "corrected_text" and other entries for a complete report.
#' @importFrom dplyr case_when
#' @importFrom ellmer chat_ollama
#' @export



design_questions <- function(
  outcome,
  level = "Remember",
  type = "Statements",
  number = 10,
  duration = 1,
  difficulty = "low",
  constraints = "There is no other constraint.",
  model = "creating"
){
  
  outcomes <- base::tolower(outcome)
  
  if (base::length(outcomes) == 1){
    outcomes <- outcomes[1]
  } else if (base::length(outcomes) == 2){
    outcomes <- base::paste(outcomes[1],outcomes[2], sep = " and ")
  } else {
    outcomes <- base::paste(base::paste(outcomes[1:(base::length(outcomes)-1)], collapse = ", "), outcomes[base::length(outcomes)], sep = ", and ")
  }
  
  level <- dplyr::case_when(
    level == "Remember" ~ base::paste0(" should allow the student to demonstrate his or her knowledge about ", outcomes, "."),
    level == "Understand" ~ base::paste0(" should allow the student to demonstrate his or her understanding of ", outcomes, "."),
    level == "Apply" ~ base::paste0(" should allow the student to demonstrate his or her ability to apply concepts or make computations related to ", outcomes, "."),
    level == "Analyze" ~ base::paste0(" should allow the student to demonstrate his or her ability to decompose a problem related to ", outcomes, " and see its different components and their relations."),
    level == "Synthesize" ~ base::paste0(" should allow the student to demonstrate his or her ability to synthesize available information about ", outcomes, ", focusing on the most relevant parts of the situation."),
    level == "Evaluate" ~ base::paste0(" should allow the student to demonstrate his or her ability to identify the consequences of a course of action related to ", outcomes, " and appraise its desirability for various stakeholders."),
    level == "Create" ~ base::paste0(" should allow the student to demonstrate his or her ability to design innovative ways to address a problem in the field of ", outcomes, "."),
  )
  
  if (type == "Statements"){
    
    instructions <- c(
      base::paste0("Please design a series of ", number, " independent true or false statements about ", outcomes, "."),
      base::paste0("Each statement ", level),
      base::paste0("Each statement should be of ", difficulty, " difficulty."),
      constraints
    )
    
  } else if (type == "Alternatives"){
    
    instructions <- c(
      base::paste0("Please design a series of ", number, "distinct situations about ", outcomes, " in which the validity of the choices proposed to the student changes across situations (i.e., what is true in a situation may be wrong in another situation)."),
      base::paste0("Each situation ", level),
      base::paste0("Each proposition should be of ", difficulty, " difficulty in each situation."),
      constraints
    )
    
  } else if (type == "Computation"){
    
    instructions <- c(
      base::paste0("Please design a series of ", number, "independent exercises about ", outcomes, " in which the student must compute a value using provided data."),
      base::paste0("Each exercise ", level),
      base::paste0("Each exercise should be of ", difficulty, " difficulty and require about ", duration, " minutes."),
      constraints
    )
    
  } else if (type == "Essay"){
    
    instructions <- c(
      base::paste0("Please design a series of ", number, "independent open-ended questions about ", outcomes, " requiring no computations."),
      base::paste0("Each question ", level),
      base::paste0("Each question should be of ", difficulty, " difficulty and require about ", duration, " minute(s) to address."),
      constraints
    )
    
  } else {
    
    instructions <- c(
      base::paste0("Please design a series of ", number, "independent open-ended problems about ", outcomes, " and requiring computations."),
      base::paste0("Each problem ", level),
      base::paste0("Each problem should be of ", difficulty, " difficulty and require about ", duration, " minute(s) to address."),
      constraints
    )
    
  }
  
  prompt <- base::paste0(base::paste(instructions, collapse = "\n"))
  
  chat <- ellmer::chat_ollama(model = model)
  
  chat$chat(prompt)
}
