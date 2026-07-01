# Load required packages
library(shiny)
library(jsonlite)
library(stringr)
library(dplyr)
library(ggplot2)
library(shinythemes)
library(devtools)
library(pkgbuild)
library(roxygen2)

get_problem_path <- function() {
  if (file.exists("problems.json")) {
    return("problems.json")
  }
  system.file("extdata", "problems.json", package = "GradeR")
}

db_load_problems <- function(file = NULL) {
  if (is.null(file)) {
    file <- get_problem_path()
  }
  if (file.exists(file)) {
    tryCatch({
      jsonlite::fromJSON(file)
    },error = function(e){
      warning("Failed to parse JSON file:", e$message)
      list()
    })
    
  } else {
    warning("File does not exist:", file)
    list()
  }
}

db_save_code_problem <- function(problem_id, function_name, test_cases, description = "", file = "problems.json") {
  if (grepl(system.file(package = "GradeR"), file, fixed = TRUE)) {
    stop("Cannot write to internal package file. Please specify a writable path.")
  }
  problems <- db_load_problems(file)
  problems[[problem_id]] <- list(
    function_name = function_name,
    test_cases = test_cases,
    description = description
  )
  write(toJSON(problems, pretty = TRUE, auto_unbox = TRUE), file)
}

run_test_cases <- function(user_function, test_cases) {
  if (is.data.frame(test_cases)) {
    test_cases <- lapply(seq_len(nrow(test_cases)), function(i) {
      row <- test_cases[i, ]
      list(input = row$input[[1]], expected = row$expected[[1]])
    })
  }
  
  results <- lapply(test_cases, function(test) {
    input_raw <- test$input
    input <- if (is.list(input_raw)) input_raw else as.list(input_raw)
    expected <- test$expected
    
    exec_time <- system.time(
      result <- tryCatch({
        output <- do.call(user_function, input)
        list(pass = identical(output, expected), output = output)
      }, error = function(e) {
        list(pass = FALSE, output = as.character(e))
      })
    )
    mem_info <- as.numeric(object.size(result$output)) / 1024^2
    
    c(input = paste(unlist(input), collapse = ","),
      expected = paste(expected, collapse = ","),
      output = paste(result$output, collapse = ","),
      pass = result$pass,
      time = round(exec_time[3], 4),
      memory_MB = round(mem_info, 2))
  })
  
  as.data.frame(do.call(rbind, results), stringsAsFactors = FALSE)
}

analyze_code <- function(code) {
  feedback <- c()
  if (grepl("for\\s*\\(", code)) {
    feedback <- c(feedback, "Consider using vectorized functions instead of 'for' loops.")
  }
  if (!grepl("stopifnot|tryCatch", code)) {
    feedback <- c(feedback, "Consider adding error handling mechanisms.")
  }
  if (grepl("read\\.csv|scan", code)) {
    feedback <- c(feedback, "Avoid I/O operations in function code. Use function arguments instead.")
  }
  if (grepl("print|cat", code)) {
    feedback <- c(feedback, "Avoid using print/cat inside your function unless required.")
  }
  if (grepl("if\\s*\\(.*==.*\\)", code)) {
    feedback <- c(feedback, "Consider using 'identical()' instead of '==', especially for complex objects.")
  }
  if (!grepl("<-\\s*function", code)) {
    feedback <- c(feedback, "Make sure you define a function using '<- function(...)'.")
  }
  feedback
}

app_ui <- function(){
  navbarPage(
    title = "R Code Testing Tool",
    id = "navbar",
    theme = shinytheme("flatly"),
    
    #Welcome page
    tabPanel("Welcome",
             fluidPage(
               tags$h1("GradeR"),
               tags$h4("Authors: Shagufta , Kacper Geisshirt"),
               br(),
               actionButton("go_student", "Go to Student Section", class = "btn-primary"),
               actionButton("go_instructor", "Go to Instructor Section", class = "btn-success")
             )
    ),
    
    tabPanel("Student Tab",value = "student_tab",
             sidebarLayout(
               sidebarPanel(
                 textInput("student_id", "Enter Student ID:"),
                 selectInput("problem_id", "Select Problem number:", choices = NULL),
                 uiOutput("student_sidebar")
               ),
               mainPanel(
                 tabsetPanel(
                   tabPanel("\U0001F9EA Test Case Results", tableOutput("results_table")),
                   tabPanel("\U0001F4CB Code Feedback", verbatimTextOutput("code_feedback")),
                   tabPanel("\U0001F4CA Performance Metrics", uiOutput("performance_table")),
                   tabPanel("\U0001F4C8 Objective Question Results", uiOutput("score"))
                 )
               )
             )
    ),
    
    tabPanel("Instructor Login",value = "instructor_tab",
             sidebarLayout(
               sidebarPanel(
                 passwordInput("admin_password", "Enter Instructor Password:"),
                 actionButton("verify_pass", "Login")
               ),
               mainPanel(
                 uiOutput("instructor_ui")
               )
             )
    )
  )
}

app_server <- function(input, output, session) {
  problems <- reactiveVal()
  student_attempted <- reactiveValues()
  student_score <- reactiveValues()
  load_problems <- function() {
    problems(db_load_problems())
    updateSelectInput(session, "problem_id", choices = names(problems()))
    updateSelectInput(session, "delete_problem_id", choices = names(problems()))
  }
  
  observe({ load_problems() })
  
  observeEvent(input$go_student, {
    updateTabsetPanel(session, "navbar", selected = "student_tab")
  })
  
  observeEvent(input$go_instructor, {
    updateTabsetPanel(session, "navbar", selected = "instructor_tab")
  })
  
  output$student_sidebar <- renderUI({
    req(input$problem_id)
    problem <- problems()[[input$problem_id]]
    
    ui <- list(
      
    )
    
    if (!is.null(problem$function_name) && trimws(problem$function_name) != "") {
      ui <- append(ui, list(
        tags$div(
          style = "margin-top:15px;",
          tags$label("Description:"),
          tags$p(style = "font-style: italic; color: #555;",
                 ifelse(is.null(problem$description) || trimws(problem$description) == "", "None", problem$description))
        ),
        fileInput("code_file", "Upload R script or paste code below:"),
        textAreaInput("code_input", "Paste Code:", rows = 10),
        actionButton("submit_btn", "Submit Code", class = "btn-primary")
      ))
      
    } else if (!is.null(problem$objective_questions)) {
      
      q <- problem$objective_questions
      
      if (is.null(q$question) || is.null(q$options) || is.null(q$answer)) {
        ui <- append(ui, list(tags$p("Invalid objective question format.")))
      } else {
        ui <- append(ui, list(
          radioButtons(
            inputId = "obj_q1",
            label = q$question,
            choices = q$options
          ),
          actionButton("submit_objective", "Submit Answer", class = "btn-success"),
          verbatimTextOutput("objective_results")
        ))
      }
    }
    
    ui
  })
  observeEvent(input$submit_objective, {
    req(input$problem_id)
    problem <- problems()[[input$problem_id]]
    q <- problem$objective_questions
    
    question_id <- input$problem_id
    input_id <- "obj_q1"
    selected <- input[[input_id]]
    correct <- q$answer
    
    if (!is.null(student_attempted[[question_id]]) && student_attempted[[question_id]]) {
      showNotification("You've already answered this question.", type = "error")
      return()
    }
    
    student_attempted[[question_id]] <- TRUE
    
    if (selected == correct) {
      student_score[[question_id]] <- data.frame(
        Problem = question_id,
        Your_Answer = selected,
        Result = "Correct",
        Score = 1
      )
    } else {
      student_score[[question_id]] <- data.frame(
        Problem = question_id,
        Your_Answer = selected,
        Result = "Incorrect",
        Score = 0
      )
    }
  })
  
  
  output$score <- renderUI({
    scores <- reactiveValuesToList(student_score)
    if (length(scores) == 0) {
      return(HTML("<div style='color: #888;'>No submissions yet.</div>"))
    }
    
    df <- do.call(rbind, scores)
    total <- sum(as.numeric(df$Score), na.rm = TRUE)
    possible <- nrow(df)
    percent <- round((total / possible) * 100, 2)
    
    table_rows <- paste(apply(df, 1, function(row) {
      paste0("<tr><td>", row["Problem"], "</td><td>", row["Your_Answer"], "</td><td>", row["Result"], "</td><td>", row["Score"], "</td></tr>")
    }), collapse = "")
    
    summary_row <- paste0(
      "<tr style='font-weight:bold; background-color:#f1f1f1;'><td>Total</td><td></td><td>", total, " / ", possible, " (", percent, "%)</td><td></td></tr>"
    )
    
    table_html <- paste0(
      "<table class='table table-bordered' style='width:100%;'>",
      "<thead><tr><th>Problem</th><th>Your Answer</th><th>Result</th><th>Score</th></tr></thead><tbody>",
      table_rows,
      summary_row,
      "</tbody></table>"
    )
    
    HTML(table_html)
  })
  
  
  output$problem_description <- renderText({
    req(input$problem_id)
    desc <- problems()[[input$problem_id]]$description
    if (is.null(desc) || trimws(desc) == "") "None" else desc
  })
  
  observeEvent(input$submit_btn, {
    req(input$problem_id)
    problem <- problems()[[input$problem_id]]
    code <- if (!is.null(input$code_file)) {
      readLines(input$code_file$datapath)
    } else {
      stringr::str_split(input$code_input, "\n")[[1]]
    }
    eval_env <- new.env()
    tryCatch({
      eval(parse(text = code), envir = eval_env)
      if (!exists(problem$function_name, envir = eval_env)) {
        stop("Function not found. Did you define '", problem$function_name, "'?")
      }
      user_function <- get(problem$function_name, envir = eval_env)
      
      user_function <- get(problem$function_name, envir = eval_env)
      results <- run_test_cases(user_function, problem$test_cases)
      
      results$Result <- ifelse(results$pass == "TRUE",
                               '<span style="background-color:#c3e6cb;padding:3px 6px;border-radius:4px;">Okay</span>',
                               ifelse(grepl("timeout", results$output, ignore.case = TRUE),
                                      '<span style="background-color:#ffeeba;padding:3px 6px;border-radius:4px;">Timeout</span>',
                                      '<span style="background-color:#f5c6cb;padding:3px 6px;border-radius:4px;">Error</span>'))
      
      results_display <- results[, c("input", "expected", "output", "Result")]
      
      output$results_table <- renderUI({
        HTML(
          paste0(
            "<table class='table table-bordered'>",
            "<thead><tr><th>Input</th><th>Expected</th><th>Output</th><th>Result</th></tr></thead><tbody>",
            paste(apply(results_display, 1, function(row) {
              paste0("<tr><td>", row["input"], "</td><td>", row["expected"], "</td><td>", row["output"], "</td><td>", row["Result"], "</td></tr>")
            }), collapse = ""),
            "</tbody></table>"
          )
        )
      })
      
      output$performance_table <- renderUI({
        if (!all(c("input", "time.elapsed", "memory_MB", "pass") %in% colnames(results))) {
          return(HTML("<div style='color: red;'>\u274C Unable to generate performance metrics.</div>"))
        }
        
        perf_data <- results[, c("input", "time.elapsed", "memory_MB")]
        total_tests <- nrow(results)
        passed_tests <- sum(results$pass == "TRUE")
        score_percent <- round((passed_tests / total_tests) * 100, 2)
        
        summary_color <- if (score_percent >= 50) "#28a745" else "#dc3545"
        status_msg <- if (score_percent >= 50) {
          "<div style='padding:10px; background-color:#d4edda; color:#155724; border:1px solid #c3e6cb; border-radius:5px;'>\u2705 Passed! Great job!</div>"
        } else {
          "<div style='padding:10px; background-color:#f8d7da; color:#721c24; border:1px solid #f5c6cb; border-radius:5px;'>\u274C Failed. Try again.</div>"
        }
        
        summary_html <- paste0(
          "<tr><td><b style='color:", summary_color, "'>Total Score</b></td>",
          "<td style='color:", summary_color, "'>", passed_tests, " / ", total_tests, " (", score_percent, "%)</td>",
          "<td></td></tr>"
        )
        
        table_rows <- paste(apply(perf_data, 1, function(row) {
          paste0("<tr><td>", row["input"], "</td><td>", row["time.elapsed"], "</td><td>", row["memory_MB"], "</td></tr>")
        }), collapse = "")
        
        table_html <- paste0(
          "<table class='table table-bordered' style='width:100%;'>",
          "<thead><tr><th>Input</th><th>Time Elapsed</th><th>Memory (MB)</th></tr></thead><tbody>",
          table_rows,
          summary_html,
          "</tbody></table>"
        )
        
        HTML(paste0(table_html, status_msg))
      })
      
      output$code_feedback <- renderPrint({
        analyze_code(paste(code, collapse = "\n"))
      })
      
    }, error = function(e) {
      output$results_table <- renderUI({
        HTML(paste0("<div style='color:red;'><b>Error:</b> ", as.character(e), "</div>"))
      })
      output$performance_table <- renderUI({
        HTML("<div style='color:red;'>Code could not be parsed.</div>")
      })
      output$code_feedback <- renderPrint("Code could not be parsed or function not found.")
    })
  })
  observeEvent(input$delete_problem, {
    req(input$delete_problem_id)
    all_problems <-db_load_problems()
    all_problems[[input$delete_problem_id]] <- NULL
    write(toJSON(all_problems, pretty = TRUE, auto_unbox = TRUE), "problems.json")
    load_problems()
    showNotification("Problem deleted successfully.", type = "message")
  })
  # Instructor panel logic
  instructor_logged_in <- reactiveVal(FALSE)
  
  observeEvent(input$verify_pass, {
    if (input$admin_password == "admin123") {
      instructor_logged_in(TRUE)
    } else {
      showNotification("Incorrect password.", type = "error")
    }
  })
  
  output$instructor_ui <- renderUI({
    if (instructor_logged_in()) {
      isolate({
        existing_problems <- names(problems())
      })
      tagList(
        h4("Instructor: Add New Task"),
        selectInput("question_type","Question Type", choices = c("Code","Objective")),
        conditionalPanel(
          condition = "input.question_type == 'Code'",
          textInput("new_problem_id", "Problem ID", placeholder = "e.g., Problem 1"),
          textInput("new_function_name", "Expected Function Name"),
          textAreaInput("new_test_cases", "Test Cases (as JSON)",placeholder = '[{"input": [1, 2], "expected": 3}]', rows = 5),
          textAreaInput("new_description", "Description (optional)", rows = 3)
        ),
        
        conditionalPanel(
          condition = "input.question_type == 'Objective'",
          textInput("obj_problem_id", "Problem ID", placeholder = "e.g., Objective 1"),
          textInput("obj_question", "Question Text"),
          textInput("obj_options", "Options (comma-separated)", placeholder = "e.g., 2, 4, 22, Error"),
          textInput("obj_answer", "Correct Answer")
        ),
        
        actionButton("add_problem", "\u2795 Add Problem", class = "btn-success"),
        hr(),
        
        h4('Delete Existing Problem'),
        selectInput('delete_problem_id','Select problem to Delete:', choices = existing_problems),
        actionButton("delete_problem","Delete Problem", class = "btn-danger")
      )
    }
  })
  
  observeEvent(input$add_problem, {
    if (input$question_type == 'Code') {
      if (input$new_problem_id == "" || input$new_function_name == "" || input$new_test_cases == "") {
        showNotification("Please fill in all required fields.", type = "error")
        return()
      }
      tryCatch({
        if (!jsonlite::validate(input$new_test_cases)) {
          showNotification("Invalid JSON format in test cases!", type = "error")
          return()
        }
        
        test_cases <- jsonlite::fromJSON(input$new_test_cases)
        db_save_code_problem(
          problem_id = input$new_problem_id,
          function_name = input$new_function_name,
          test_cases = test_cases,
          description = input$new_description
        )
        load_problems()
        showNotification("Code problem added!", type = "message")
        updateTextInput(session, "new_problem_id", value = "")
        updateTextInput(session, "new_function_name", value = "")
        updateTextAreaInput(session, "new_test_cases", value = "")
        updateTextAreaInput(session, "new_description", value = "")
      }, error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
      })
    } else if (input$question_type == "Objective"){
      if (input$obj_problem_id == "" || input$obj_question == "" || input$obj_options == "" || input$obj_answer == "") {
        showNotification("Please fill in all required fields", type = "error")
        return()
      }
      tryCatch({
        options = trimws(strsplit(input$obj_options, ",")[[1]])
        answer = input$obj_answer
        if (!(answer %in% options)) {
          showNotification("The answer must match one of the provided options.", type = "error")
          return()
        }
        objective_questions <- list(
          question = input$obj_question,
          options = options,
          answer = answer
        )
        db_save_objective_problem(
          problem_id = input$obj_problem_id,
          objective_questions = objective_questions
        )
        load_problems()
        showNotification("Objective question added!", type = "message")
        updateTextInput(session, "obj_problem_id", value = "")
        updateTextInput(session, "obj_question", value = "")
        updateTextInput(session, "obj_options", value = "")
        updateTextInput(session, "obj_answer", value = "")
      }, error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
      })
    }
  })
}
run_app <- function() {
  shinyApp(ui = app_ui(), server = app_server)
}
run_app()
