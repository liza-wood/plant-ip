# Testing with the API
library(httr)
library(jsonlite)
library(stringr)
source('keys.R')
source('code/03_classify_claims/functions.R')
instructions <- readtext::readtext('code/01_databases/uspto/plant-varieties/05_classify/instructions_identify_text.txt')$text

instructions <- "I will provide text from a patent record for plants."

chatGPT_img <- function(prompt, 
                        image_url,
                        modelName = "gpt-4o",
                        max_tokens = max_tokens,
                        detail = "high",
                        apiKey = gptkey) {
  
  response <- POST(
    url = "https://api.openai.com/v1/chat/completions", 
    add_headers(Authorization = paste("Bearer", apiKey)),
    content_type_json(),
    encode = "json",
    body = list(
      model = modelName,
      temperature = .5,
      top_p = 1,
      max_tokens = max_tokens,
      messages = list(
        list(
          role = "user",
          content = list(
            list(type = "text", text = prompt),
            list(
              type = "image_url",
              image_url = list(url = image_url, detail = detail)
            )
          )
        )
      )
    )
  )
  
  if(status_code(response)>200) {
    stop(content(response))
  }
  
  trimws(content(response)$choices[[1]]$message$content)
}

# 1 Get image
# 2 Run through each page
traits_t.5 <- list()
for(i in 1:6){
  Sys.sleep(.2)
  traits_t.5[[i]] <- chatGPT_img(prompt = "This is a plant patent document. What are the traits of this specific plant variety that the text describes? Avoid including general information about the plant, and focus only on the innovative aspects or specific traits that have been claimed as part of the patent. Be succinct and respond in less than 10 words. If no novel traits are described, respond 'none'",
                  image_url = paste0("https://github.com/liza-wood/liza-wood.github.io/raw/main/img/US4806652_", i, ".png"),
                  max_tokens = 50)
}


instructions <- "This is a plant patent text. Analyze the text as if you are an expert in plant breeding and agronomy and take your time. What are the traits of this specific plant variety that the text describes? Be succinct and respond with only the novel traits, separated by commas. Respond in less than 20 words. Avoid including general information about the plant, and focus only on the innovative aspects or specific traits that have been claimed as part of the patent."
res <- chatGPT_rep_inst(sample_df$summary_text[2], 
                         temperature = 0, 
                         modelName = "gpt-4.1", 
                        max_tokens = 200)
res3 <- chatGPT_rep_inst(sample_df$summary_text[3], 
                        temperature = 0, 
                        modelName = "gpt-4.1", 
                        max_tokens = 200)
instructions <- "There are many approaches to sustainability. One is focused on efficiency gains, particularly through a focus on traits like higher yield, herbicide resistance, or improved growth rate. A second is focused on more ecological resilience, such as biotic stress resistance, abiotic stress resistance, or contributing to a healthier environment. There are also traits that have nothing to do with sustainability, such as the taste, color, or smell of the plant. I am going to share the text of a plant patent. Analyze the text as if you are an expert in plant breeding and agronomy, with a critical eye for what kind of sustainability pathway this plant is supporting (or not). Analyze the text and tell me succintly, in 50 words or less, what the types of novel traits this plant has."
resx <- chatGPT_rep_inst(sample_df$summary_text[1], 
                         temperature = 0, 
                         modelName = "gpt-4.1", 
                         max_tokens = 200)
resx2 <- chatGPT_rep_inst(sample_df$summary_text[2], 
                         temperature = 0, 
                         modelName = "gpt-4.1", 
                         max_tokens = 200)




pdftools::pdf_convert("https://patentimages.storage.googleapis.com/12/08/cd/d67b3545732a95/US4806652.pdf")

library(png)
library(grid)
library(gridExtra)

# Define the file paths of your PNG images
files <- c("US4806652_1.png", "US4806652_2.png", "US4806652_3.png",
           "US4806652_4.png", "US4806652_5.png", "US4806652_6.png")

# Read the PNG files into a list
images <- lapply(files, function(file) {
  img <- readPNG(file)
  rasterGrob(img, interpolate = TRUE)
})

# Combine the images into a grid (adjust the number of rows/columns as needed)
grid.arrange(grobs = images, ncol = 1)  # Arrange them vertically (1 column)

# Save the combined images as a PNG
png("combined_images.png", width = 6400, height = 9600, , res = 600)
grid.arrange(grobs = images, ncol = 1)  # Arrange them vertically (1 column)
dev.off()







# Start: $45.22
class_results_t1_p1_gpt4 <- list()

for(i in 1:nrow(df_c)){ 
  if(is.na(df_c$abstract[i])){ next }
  # i 651 throwing error, manually skipped
  class_results_t1_p1_gpt4[[i]] <- chatGPT_rep_inst(df_c$abstract[i], 
                                                    temperature = 1, 
                                                    modelName = "gpt-4")
  names(class_results_t1_p1_gpt4)[i] <- df_c$id[i]
  if(i %in% seq(120, nrow(df_c), by = 120)){
    # chatgpt has a tokens per minute max (10,000 per min), so approx every 5 runs
    # 10,000 was when I was tier 1 (so i skipped by = 5)
    # I was upgraded to tier 3 so now it is 80,000 per min, so skip by = 40
    # Upgraded again to tier 4, so now 300,000 per min, so skip by = 120
    Sys.sleep(60)
  }
  saveRDS(class_results_t1_p1_gpt4, 'data/class_results_t1_p1_gpt4_historic_may22.RDS')
}