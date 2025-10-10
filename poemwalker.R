
#main function requested from app
word_transfer <- function(word,
                          words_list,
                          #for filters
                          filter_method = c('anti_letter_position','nchar'),
                          nchars = 2,
                          match_position = 1,
                          
                          #for scores
                          score_method ="reverse_alphabet",
                          matrix = NULL){
  print('start of transfer function')
  #per word transfer
  #for(word in passage){
    #filter for skipping certain words?
    #if(word %in% c()){next}
    #split into letters
    word_as_list <- strsplit(word,"")[[1]]
    
    #create temp english dict list
    temp_list <- words_list
    
    ##filter the temp list based on different methods
    return_index <- dictionary_filter_options(
      word_list = temp_list, 
      word_vector = word_as_list,
      methods = filter_method,
      match_letter_position = match_position,
      nchars_low = nchar(word) - nchars,
      nchars_high = nchar(word) + nchars
    )
    
    temp_list <- temp_list[return_index]
    
    #score possible word transfers
    selection_list <- word_transfer_scores(word_list = temp_list, 
                                      word = word, 
                                      score_method = score_method,
                                      matrix = matrix)
    browser()
    selection_words <- temp_list[selection_list <= min(unlist(selection_list))+5]
    selection_words <- selection_words[1:min(10, length(selection_words))]
    ret <- paste0(selection_words, collapse = ".")
    #}
  return(ret)
}

#function to split a word and only return a certain letter position
splitter<-function(x,lt){
  if(nchar(x) < lt){
    ret <- ""
  } else {
    ret <- (strsplit(x,"")[[1]][[lt]])
  }
  return(ret)
}

#function to filter the dictionary to specific possible words before doing a scoring
dictionary_filter_options <- function(
    word_list = temp_list,
    word_vector = c("t","e","m","p"),
    methods = c("letter_position","anti_letter_position","nchar"),#"parts_of_speech",""),
    match_letter_position = 1,
    nchars_low = 0,
    nchars_high = 10){
  #browser()
  ret <- c(rep(TRUE, length(word_list)))
  #no letters match
  if("anti_letter_position" %in% methods){
    for(lt in 1:length(word_vector)){
      letter_index_list <- lapply(word_list, function(x) splitter(x,lt))
      ret <- ret & !(letter_index_list == word_vector[lt])
    }
  }
  
  #letter in the nth position matches
  if("letter_position" %in% methods){
    if(match_letter_position > length(word_vector)){match_letter_position = match_letter_position - word_vector}
    letter_index_list <- lapply(word_list, function(x) splitter(x,match_letter_position))
    ret <- ret & (letter_index_list == word_vector[match_letter_position])
    }
  
  if("nchar" %in% methods){
    ret <- ret & (nchar(word_list) >= nchars_low & nchar(word_list) <= nchars_high)
  }
  return(ret)
}

#word transfering functions
word_transfer_scores <- function(word_list = temp_list, 
                                 word = word, 
                                 score_method = "alphabet",
                                 matrix = alphabet_matrix){
  #browser()
  if(score_method %in% c("alphabet",'reverse_alphabet','random_alphabet','preffered_alphabet')){
    selection_list <- lapply(word_list, function(x) alphabet_assignment(x, word, matrix))
  }

  if(score_method == "edit_distance"){
    selection_list <- lapply(word_list, function(x) strdist(x, word))
  }
  
  if(score_method == "forward_rolling"){
    selection_list <- lapply(word_list, function(x) alphabet_assignment(x, word, alphabet_matrix))
    selection_list <= roll_width
  }
  
  return(selection_list)
}

alphabet_assignment <- function(word1, word2,matrix){
  w1 <- strsplit(word1,"")[[1]]
  w2 <- strsplit(word2,"")[[1]]
  m = length(w1) 
  n = length(w2)
  ret = abs(m - n)*5 #this calculates the difference in length multiply by 15 to penazile having different lengths more
  for(lt in 1:min(m,n)){
    #print(ret)
    ret = ret + matrix[w1[lt],w2[lt]]
  } 
  return(ret)
}

rolling_assignment <- function(word1, word2,matrix){
  w1 <- strsplit(word1,"")[[1]]
  w2 <- strsplit(word2,"")[[1]]
  m = length(w1) 
  n = length(w2)
  ret = abs(m - n)*5 #this calculates the difference in length multiply by 15 to penazile having different lengths more
  for(lt in 1:min(m,n)){
    #print(ret)
    ret = ret + matrix[w1[lt],w2[lt]]
  } 
  return(ret)
}

#wordnet stuff
# library(wordnet)
# library(rJava)
# wordnet::setdict('WNdb-3.0/dict')
# 
# # Function to parse WordNet data files
# read_wordnet_file <- function(file_path) {
#   # Open the file for reading
#   lines <- readLines(file_path, warn = FALSE)
#   
#   # Filter out comments (lines starting with a space or '#')
#   data_lines <- lines[!grepl("^[ ]*#", lines)]
#   browser()
#   # Parse each line into a structured format
#   parsed_data <- lapply(data_lines, function(line) {
#     # Split the line into fields based on spaces
#     fields <- strsplit(line, " ")[[1]]
#     
#     # Return the fields as a list
#     list(
#       synset_offset = fields[1],  # Synset offset
#       lex_filenum = fields[2],   # Lexical file number
#       pos = fields[3],           # Part of speech
#       word_count = as.integer(fields[4]),  # Word count
#       words = fields[5:(4 + as.integer(fields[4]))],  # Words in the synset
#       pointer_count = as.integer(fields[5 + as.integer(fields[4])]),  # Pointer count
#       pointers = fields[(6 + as.integer(fields[4])):length(fields)]  # Pointers
#     )
#   })
#   
#   return(parsed_data)
# }
# 
# # Example usage
# # Replace 'path_to_wordnet_dict' with the actual path to your WordNet dictionary files
# wordnet_dir <- "WNdb-3.0/dict"
# noun_file <- file.path(wordnet_dir, "data.noun")
# 
# # Read and parse the noun data file
# noun_data <- read_wordnet_file(noun_file)
# 
# # Print the first few entries
# print(noun_data[1:5])
# reverse_alphabet_assignment <- function(word1, word2){
#   w1 <- strsplit(word1,"")[[1]]
#   w2 <- strsplit(word2,"")[[1]]
#   m = length(w1) 
#   n = length(w2)
#   ret = abs(m - n)*5 #this calculates the difference in length multiply by 15 to penazile having different lengths more
#   for(lt in 1:min(m,n)){
#     #print(ret)
#     ret = ret + reverse_alphabet_matrix[w1[lt],w2[lt]]
#   } 
#   return(ret)
# }

###OBSOLETE
#self written wagner fischer just use strdist package
# wagner_fischer <- function(word1, word2){
#   # for all i and j, d[i,j] will hold the distance between
#   # the first i characters of s and the first j characters of t
#   # note that d has (m+1)*(n+1) values
#   m = nchar(word1) + 1
#   n = nchar(word2) + 1
#   w1 <- strsplit(word1, "")[[1]]
#   w2 <- strsplit(word2, "")[[1]]
#   w1 <- append(w1,"", 0)
#   w2 <- append(w2, "", 0)
#   if(m < n){w1 <- append(w1, rep("",times = n-m))}
#   if(m > n){w1 <- append(w2, rep("",times = m-n))}
#   d = matrix(0, nrow = m, ncol = n)
#   
#   #set each element in d to zero
#   
#   # source prefixes can be transformed into empty string by
#   # dropping all characters
#   d[0,0]<-0
#   for(i in 2:m){
#     d[i, 1] <- i-1}
#   
#   # target prefixes can be reached from empty source prefix
#   # by inserting every character
#   for(j in 2:n){
#     d[1, j] <- j-1}
#   
#   for(j in 2:n){
#     for(i in 2:m){
#       if(w1[i] == w2[j]){
#         substitutionCost <- 0
#       } else {
#         substitutionCost <- 1
#       }
#       #browser()
#       d[i, j] <- min(d[i-1, j] + 1,                   # deletion
#                      d[i, j-1] + 1,                   # insertion
#                      d[i-1, j-1] + substitutionCost)  # substitution
#     }}
#   #print(d)
#   return(d[m, n])
# }


