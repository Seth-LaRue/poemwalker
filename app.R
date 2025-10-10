###SHINY CODE
#Libraries ----
library(shiny)
library(shinyjs)
library(stringdist)
library(dplyr)
#static inputs ----
words_alpha <- read.csv('words_alpha.txt')
temp_list <- words_list <- (words_alpha$a)
words_list_atomic <- lapply(words_list, function(x) strsplit(x,"")[[1]])

normal_alphabet_matrix <- matrix(data = c(0:25,
                                    1,0,1:24,
                                    2:1,0,1:23,
                                    3:1,0,1:22,
                                    4:1,0,1:21,
                                    5:1,0,1:20,
                                    6:1,0,1:19,
                                    7:1,0,1:18,
                                    8:1,0,1:17,
                                    9:1,0,1:16,
                                    10:1,0,1:15,
                                    11:1,0,1:14,
                                    12:1,0,1:13,
                                    13:1,0,1:12,
                                    14:1,0,1:11,
                                    15:1,0,1:10,
                                    16:1,0,1:9,
                                    17:1,0,1:8,
                                    18:1,0,1:7,
                                    19:1,0,1:6,
                                    20:1,0,1:5,
                                    21:1,0,1:4,
                                    22:1,0,1:3,
                                    23:1,0,1:2,
                                    24:1,0,1,
                                    25:0
), byrow = T, nrow = 26, ncol = 26, dimnames = list(list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"),
                                                    list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z")))

reverse_alphabet_matrix <- matrix(nrow = 26, ncol = 26, dimnames = list(list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"),
                                                                         list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z")))

for(xin in 1:26){
  for(yin in 1:26){
    reverse_alphabet_matrix[xin, yin] = normal_alphabet_matrix[xin,27-yin]
  }
}

random_alphabet_matrix <- matrix(data = sample(1:26, 676,replace = T), nrow = 26, ncol = 26, dimnames = list(list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"),
                                                                        list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z")))

# preffered_alphabet_matrix <- matrix(nrow = 26, ncol = 26, dimnames = list(list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"),
#                                                                          list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z")))

#ui ----
ui <- fluidPage(
  titlePanel("Clickable Text with Pop-Up Options"),
  
  sidebarLayout(
    sidebarPanel(
      radioButtons("input_type", "Input method:",
                   choices = c("Paste text" = "paste", "Upload file" = "file")),
      conditionalPanel(
        "input.input_type == 'paste'",
        textAreaInput("raw_text", "Enter your text here:", rows = 5)
      ),
      conditionalPanel(
        "input.input_type == 'file'",
        fileInput("file", "Upload a .txt file",
                  accept = c(".txt"))
      ),
      shiny::wellPanel(
        # filter_method = c('letter_position','nchar'),
        #                nchars = 2,
        #                score_method ="reverse_alphabet")
        checkboxGroupInput('filter.method', 
                      "Select the filter method. This will be applied to the dictionary to eliminate certain choices we would rather avoid.",
                     choices = c("non-matching letter position" = "anti_letter_position",
                                 "letter position matching" = "letter_position", 
                                 "Number of Characters" = "nchars"
                                 ),
                     selected = c("anti_letter_position","nchars")),
        numericInput("filter.letter_position_position","Which letter position should match between the old and new word? Words shorter than position will assume a wrapped integer.", value = 1, min = 1, max = 99),
        numericInput("filter.ncharacters","How many characters - more or less than the origianl word - should the new word have?", value = 1, min = 1, max = 99),
      ), 
      shiny::wellPanel(
        radioButtons("score.method",
                           "Methodology to score/select alternative words",
                           choices = c(
                           "Standard alphabet scoring" = "alphabet",
                           "Reverse alphabet scoring" = "reverse_alphabet",
                           "Random alphabet scoring" = "random_alphabet", 
                           "Preffered alphabet distance scoring" = "preffered_alphabet",
                           "Forward Rolling Method" = "forward_rolling",
                           "Edit distancing scoring" = "edit_distance")),
        numericInput("score.insertiondeletionweight","Weight for insertions and deletions of letters", value = 1, min = 0, max = 99),
        numericInput("score.prefferedalphdist", "How many letters away should be given priority for the preffered scoring method?", value = 8, min = 1, max = 25)
      ),
      actionButton('initiate_transfer',"GO GO GO")
    ),
    
    mainPanel(
      uiOutput("clickable_text")
    )
  )
)

#server ----
server <- function(input, output, session) {
  #source functions
  source("poemwalker.R")
  
  
  #define inputs
  preffered_alphabet_matrix <- reactive({
    mat <- matrix(nrow = 26, ncol = 26, dimnames = list(list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z"),                                                                              
                                                        list("a","b","c","d","e","f","g","h","i","j","k","l","m","n","o","p","q","r","s","t","u","v","w","x","y","z")))
    for(xin in 1:26){
      for(yin in 1:26){
        mat[xin, yin] = abs(input$score.prefferedalphdist - abs(xin - yin))
      }
    }
    return(mat)
  })
  
  alphabet_matrix <- reactive({
    #browser()
    if(input$score.method == "alphabet"){normal_alphabet_matrix
      } else if(input$score.method == "reverse_alphabet"){reverse_alphabet_matrix
        } else if(input$score.method == "random_alphabet"){random_alphabet_matrix
          } else if(input$score.method == "preffered_alphabet"){preffered_alphabet_matrix()
          } else {NA}
    })

  # 2.1 Reactive: read or paste in text
  full_text <- reactive({
    req(input$input_type)
    if (input$input_type == "file") {
      file <- input$file
      req(file)
      paste(readLines(file$datapath, warn = FALSE), collapse = " ")
    } else {
      req(input$raw_text)
      input$raw_text
    }
  })
  
  suggestion_list <- reactiveValues("df" = data.frame())
  
  observeEvent(paste0(input$initiate_transfer,input$clicked_word), { #this could be changed to an observe event . . . 
       txt <- full_text()
       for(char in c("!","@","#","$","%","^","&","*","(",")",""))
       txt <- gsub("[^A-Za-z]", "", txt)
       words <- strsplit(txt, "\\s+")[[1]] |> tolower()
       #browser()
       df<-data.frame(orig_word = words)
       df$new_words <- sapply(df$orig_word, function(x) word_transfer(word = x,
                                                                      words_list = words_list,
                                                                      filter_method = input$filter.method,
                                                                      nchars = input$filter.ncharacters,
                                                                      match_position = input$filter.letter_position_position,
                                                                      score_method = input$score.method,
                                                                      matrix = alphabet_matrix()))
       #browser()
       suggestion_list$df <- df
  })
  
  # 2.2 Render each word as a <span> with an onclick handler
  output$clickable_text <- renderUI({
    txt <- full_text()
    words <- strsplit(txt, "\\s+")[[1]]
    
    # Wrap each word in a span
    spans <- lapply(seq_along(words), function(i) {
      word_id <- paste0("word_", i)
      tags$span(
        id = word_id,
        words[i],
        style = "cursor: pointer; margin-right: 4px;",
        onclick = sprintf(
          "Shiny.setInputValue('clicked_word', {index: %d, text: '%s'}, {priority: 'event'})",
          i, gsub("'", "\\\\'", words[i])
        )
      )
    })
    
    # Put them inside a div
    tags$div(spans)
  })
  
  # 2.3 Observe the click and show modal with options
  observeEvent(input$clicked_word, {
    click <- input$clicked_word
    i    <- click$index
    w    <- click$text |> tolower()
    #browser()
    suggestions <-  strsplit(suggestion_list$df[i, "new_words"][[1]],"\\.")[[1]]
    showModal(modalDialog(
      title = paste0("Replace “", w, "”?"),
      radioButtons("new_word", "Choose a replacement:", choices = suggestions),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_replace", "Apply")
      ),
      easyClose = TRUE
    ))
  })
  
  # 2.4 When “Apply” is clicked, replace the word in the text and re-render
  observeEvent(input$confirm_replace, {
    removeModal()
    click <- input$clicked_word
    old_words <- strsplit(full_text(), "\\s+")[[1]]
    old_words[click$index] <- input$new_word
    
    # Update the raw_text input so the UI will rebuild
    updateTextAreaInput(
      session, "raw_text",
      value = paste(old_words, collapse = " ")
    )
  })
}

shinyApp(ui, server)

#to do 
  #1. make it so the list of words is based on our functions
  #1a. include controls for selecting
  #1b. look at performance consider methods of having continuity in choices
  
  #2. make it so the old text remains the same
  #3. fix file input
  #4. handle punctuations
  #4. change to pop-over
  #5. sleek up the UI
  #6. implement more methods
  

