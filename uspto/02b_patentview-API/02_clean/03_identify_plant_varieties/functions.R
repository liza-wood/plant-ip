chatGPT_classify <- function(instructions,
                             prompt, 
                             modelName,
                             temperature,
                             top_p,
                             max_tokens = 50,
                             apiKey = gptkey) {
  if(modelName %in% c('o3', 'o4-mini')){
    body <- list(
      model = modelName,
      max_completion_tokens = max_tokens, # max tokens not supported
      #temperature = temperature, unsupported
      #top_p = top_p, not supported
      messages = list(list(
        # Adding role and content
        role = "system",
        content = instructions),
        # Then same as before
        list(role = "user", 
             content = prompt)
      ))
  } else {
    body <- list(
      model = modelName,
      max_tokens = max_tokens,
      temperature = temperature,
      top_p = top_p,
      messages = list(list(
        # Adding role and content
        role = "system",
        content = instructions),
        # Then same as before
        list(role = "user", 
             content = prompt)
      ))
  }
  
  response <- POST(
    url = "https://api.openai.com/v1/chat/completions", 
    add_headers(Authorization = paste("Bearer", apiKey)),
    content_type_json(),
    encode = "json",
    body =  body
  )
  
  if(status_code(response)>200) {
    stop(content(response))
  }
  
  response <- content(response)
  answer <- trimws(response$choices[[1]]$message$content)
  
  # return
  df <- data.frame(answer = answer, 
                   prompt_tokens = response$usage$prompt_tokens,
                   response_tokens = response$usage$completion_tokens)
  return(df)
}

neural_net <- function(class_df, unclass_df,
                       predicted_var, input_var, threshold,
                       rm_numbers){
  clean_input <- data.frame(var = class_df[,input_var])
  class_df[,input_var] <- stringr::str_replace_all(class_df[,input_var], '[[:punct:]&&[^\n]]', " ")
  if(rm_numbers == T){
    class_df[,input_var] <- stringr::str_replace_all(class_df[,input_var], '\\d+', " ")
  }
  class_df[,input_var] <- stringr::str_squish(class_df[,input_var])
  
  unclass_df[,input_var] <- stringr::str_replace_all(unclass_df[,input_var], '[[:punct:]&&[^\n]]', " ")
  if(rm_numbers == T){
    unclass_df[,input_var] <- stringr::str_replace_all(unclass_df[,input_var], '\\d+', " ")
  }
  unclass_df[,input_var] <- stringr::str_squish(unclass_df[,input_var])
  
  df_T <- class_df %>% dplyr::filter(!! sym(predicted_var) == T)
  df_F <- class_df %>% dplyr::filter(!! sym(predicted_var) == F)
  
  # Make the training set with 80% of the known observations
  train_T <- sample_n(df_T, nrow(df_T)*.8)
  train_F <- sample_n(df_F, nrow(df_F)*.8)
  train <- rbind(train_T, train_F)
  
  # Make the testing set with 20% of the known observations
  if(input_var %in% c("description_text", "title_claim", "disclosure_text")){
    test_T <- anti_join(df_T, train_T, by = "patent_id")
    test_F <- anti_join(df_F, train_F, by = "patent_id")
    test <- rbind(test_T, test_F)
  } else if (input_var %in% c("para", "para_c")){
    test_T <- anti_join(df_T, train_T)
    test_F <- anti_join(df_F, train_F)
    test <- rbind(test_T, test_F)
  }
  
  # Dictionary based on input variable
  # dict <- df %>% filter(!is.na(title_claim))
  dict <- c(class_df[,input_var], unclass_df[,input_var])
  
  # We can then look at how many words there are in each journal, to choose the length
  summ <- summary(sapply(strsplit(dict, " "), length))
  
  # I will use the 10000 most popular words and go for a max journal word length of 110, since this is above the 3rd Q
  num_words <- 10000
  max_length <- round(summ[[5]])
  embedding_dim <- 128
  text_vectorization <- layer_text_vectorization(
    max_tokens = num_words, 
    output_sequence_length = max_length, 
  )
  
  # Adapting the text layer
  text_vectorization %>% 
    adapt(dict)
  
  get_vocabulary(text_vectorization)
  
  # You can see how this looks now with the text converted to tensors
  #dict$title_claim[1]
  #text_vectorization(matrix(dict$title_claim[1], ncol = 1))
  #text_vectorization(matrix(dict$title_claim[2], ncol = 1))
  
  # BUILDING THE MODEL ----
  # This specifies the input (the title and claim) and says it is a string. This says the shape of the data is just one, which I am not totally sure about 
  input <- layer_input(shape = c(1), dtype = "string")
  
  
  # This creates the output from the inputs? A little confused here, but this is where we specify the layers of the network, where 16 I think is a randomly chosen number for the nodes in the network. The last layer_dense is the output later, so specified as 1 for the binary classifier and sigmoid creates a probability
  
  output <- input %>% 
    text_vectorization() %>% 
    #layer_embedding(input_dim = num_words + 1, output_dim = 16) %>%
    # From successful tutorials
    layer_embedding(num_words, embedding_dim) %>%
    # Adding another?
    layer_dropout(0.5) %>% 
    layer_global_average_pooling_1d() %>%
    layer_dense(128, activation = "relu") %>% 
    layer_dropout(0.5) %>% 
    layer_dense(units = 1, activation = "sigmoid")
  
  # The model_keras function simply requires the input and output
  model <- keras_model(input, output)
  
  summary(model)
  # The compile function is where you specify certain model components, particularly the loss function where we choose the binary loss function
  model %>% compile(
    optimizer = 'rmsprop',
    loss = 'binary_crossentropy',
    metrics = c('accuracy')
  )
  
  # TRAINING AND VALIDATION ----
  # Epochs are the number of iterations, and the batch size is just somewhat randomly chosen it seems. In the example they chose 512 out of a training set that was 51,776, so 1% size batches?
  #nrow(train) *.01
  
  # Fitting the model based on the input, the output, and then specifying a few more things
  history <- model %>% fit(
    train[,input_var],
    train[,predicted_var] == 1,
    epochs = 10,
    batch_size = 5,
    #validation_split = 0.2,
    verbose=2
  )
  
  # EVLUATE TEST DATA ----
  results <- model %>% evaluate(test[,input_var], test[,predicted_var] == 1, 
                                verbose = 0)
  print(paste("Accuracy is:", round(results$accuracy, 2), "and loss is:", round(results$loss,2)))
  # It seems like the accuracy goal is 85%
  # Loss represents error, in which the lower the better
  
  # PREDICTIONS OF CLASSIFICATION DATA ----
  prediction <- model %>% predict_on_batch(unclass_df[,input_var])
  prediction <- data.frame(score = prediction)
  # You get a probability
  prediction <- prediction %>% mutate(predict_class = case_when(
    score >= threshold ~ T,
    score > threshold ~ F,
    T ~ F))
  
  unclass_df <- cbind(unclass_df, prediction)
  return(unclass_df)
}
