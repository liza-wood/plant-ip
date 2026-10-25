#https://www.manning.com/books/deep-learning-with-r
# Chapter 6
remove.packages("keras")
install.packages("keras3") # or remotes::install_github("rstudio/keras")
library(keras3) 

embedding_layer <- layer_embedding(input_dim = 1000, output_dim = 64)
max_features <- 10000                                         
maxlen <- 20                                                  
imdb <- dataset_imdb(num_words = max_features)
c(c(x_train, y_train), c(x_test, y_test)) %<-% imdb           
x_train <- pad_sequences(x_train, maxlen = maxlen)            
x_test <- pad_sequences(x_test, maxlen = maxlen)

# Error: https://stackoverflow.com/questions/77852732/error-using-keras-in-r-valueerror-only-input-tensors-may-be-passed-as-positio
# https://github.com/rstudio/keras3/issues/1428#issuecomment-2047357912
model <- keras_model_sequential() %>%
  layer_embedding(input_dim = 10000, output_dim = 8,
                  input_length = maxlen) %>%
  layer_flatten() %>%                                           
layer_dense(units = 1, activation = "sigmoid")                
model %>% compile(
  optimizer = "rmsprop",
  loss = "binary_crossentropy",
  metrics = c("acc")
)
summary(model)
history <- model %>% fit(
  x_train, y_train,
  epochs = 10,
  batch_size = 32,
  validation_split = 0.2
)
