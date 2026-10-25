#https://keras3.posit.co/articles/examples/nlp/text_classification_from_scratch.html
library(tensorflow, exclude = c("shape", "set_random_seed"))
library(tfdatasets, exclude = "shape")
library(keras3)
#use_virtualenv("r-keras")

if (!dir.exists("datasets/aclImdb")) {
  dir.create("datasets")
  download.file(
    "https://ai.stanford.edu/~amaas/data/sentiment/aclImdb_v1.tar.gz",
    "datasets/aclImdb_v1.tar.gz"
  )
  untar("datasets/aclImdb_v1.tar.gz", exdir = "datasets")
  unlink("datasets/aclImdb/train/unsup", recursive = TRUE)
}

head(list.files("datasets/aclImdb/test"))

writeLines(strwrap(readLines("datasets/aclImdb/train/pos/4229_10.txt")))

unlink("datasets/aclImdb/train/unsup", recursive = TRUE)

batch_size <- 32

raw_train_ds <- text_dataset_from_directory(
  "datasets/aclImdb/train",
  batch_size = batch_size,
  validation_split = 0.2,
  subset = "training",
  seed = 1337
)

raw_val_ds <- text_dataset_from_directory(
  "datasets/aclImdb/train",
  batch_size = batch_size,
  validation_split = 0.2,
  subset = "validation",
  seed = 1337
)

raw_test_ds <- text_dataset_from_directory(
  "datasets/aclImdb/test",
  batch_size = batch_size
)

# It's important to take a look at your raw data to ensure your normalization
# and tokenization will work as expected. We can do that by taking a few
# examples from the training set and looking at them.
# This is one of the places where eager execution shines:
# we can just evaluate these tensors using .numpy()
# instead of needing to evaluate them in a Session/Graph context.
batch <- iter_next(as_iterator(raw_train_ds))
str(batch)

c(text_batch, label_batch) %<-% batch
for (i in 1:3) {
  print(text_batch[i])
  print(label_batch[i])
}

# Having looked at our data above, we see that the raw text contains HTML break
# tags of the form '<br />'. These tags will not be removed by the default
# standardizer (which doesn't strip HTML). Because of this, we will need to
# create a custom standardization function.
custom_standardization_fn <- function(string_tensor) {
  string_tensor |>
    tf$strings$lower() |> # convert to all lowercase
    tf$strings$regex_replace("<br />", " ") |> # remove '<br />' HTML tag
    tf$strings$regex_replace("[[:punct:]]", "") # remove punctuation
}


# Model constants.
max_features <- 20000
embedding_dim <- 128
sequence_length <- 500

# Now that we have our custom standardization, we can instantiate our text
# vectorization layer. We are using this layer to normalize, split, and map
# strings to integers, so we set our 'output_mode' to 'int'.
# Note that we're using the default split function,
# and the custom standardization defined above.
# We also set an explicit maximum sequence length, since the CNNs later in our
# model won't support ragged sequences.
vectorize_layer <- layer_text_vectorization(
  standardize = custom_standardization_fn,
  max_tokens = max_features,
  output_mode = "int",
  output_sequence_length = sequence_length,
)

# Now that the vectorize_layer has been created, call `adapt` on a text-only
# dataset to create the vocabulary. You don't have to batch, but for very large
# datasets this means you're not keeping spare copies of the dataset in memory.

# Let's make a text-only dataset (no labels):
text_ds <- raw_train_ds |>
  dataset_map(\(x, y) x)
# Let's call `adapt`:
vectorize_layer |> adapt(text_ds)

vectorize_text <- function(text, label) {
  text <- text |>
    op_expand_dims(-1) |>
    vectorize_layer()
  list(text, label)
}

# Vectorize the data.
train_ds <- raw_train_ds |> dataset_map(vectorize_text)
val_ds   <- raw_val_ds   |> dataset_map(vectorize_text)
test_ds  <- raw_test_ds  |> dataset_map(vectorize_text)

# Do async prefetching / buffering of the data for best performance on GPU.
train_ds <- train_ds |>
  dataset_cache() |>
  dataset_prefetch(buffer_size = 10)
val_ds <- val_ds |>
  dataset_cache() |>
  dataset_prefetch(buffer_size = 10)
test_ds <- test_ds |>
  dataset_cache() |>
  dataset_prefetch(buffer_size = 10)

# A integer input for vocab indices.
inputs <- keras_input(shape = c(NA), dtype = "int64")

predictions <- inputs |>
  # Next, we add a layer to map those vocab indices into a space of dimensionality
  # 'embedding_dim'.
  layer_embedding(max_features, embedding_dim) |>
  layer_dropout(0.5) |>
  # Conv1D + global max pooling
  layer_conv_1d(128, 7, padding = "valid", activation = "relu", strides = 3) |>
  layer_conv_1d(128, 7, padding = "valid", activation = "relu", strides = 3) |>
  layer_global_max_pooling_1d() |>
  # We add a vanilla hidden layer:
  layer_dense(128, activation = "relu") |>
  layer_dropout(0.5) |>
  # We project onto a single unit output layer, and squash it with a sigmoid:
  layer_dense(1, activation = "sigmoid", name = "predictions")

model <- keras_model(inputs, predictions)

summary(model)

# Compile the model with binary crossentropy loss and an adam optimizer.
model |> compile(loss = "binary_crossentropy",
                 optimizer = "adam",
                 metrics = "accuracy")

epochs <- 3

# Fit the model using the train and test datasets.
model |> fit(train_ds, validation_data = val_ds, epochs = epochs)

model |> evaluate(test_ds)
