library(tidyverse)
library(tibble)
library(paletteer)

# Create a fake matrix
df <- data.frame(matrix(NA, nrow=1000, ncol=11))
df[, 1] <- 1:1000

# Populate 0/1 randomly throughout
for (i in 2:11) {
  df[, i] <- sample(c(0,1), size=1000, replace=TRUE)
}

# Adjust column names for clarity
colnames(df) <- c("ID", paste0("Item_", 1:10))

# Add score column
df$score <- rowSums(df[,2:11]) / 10

# ID Students below a certain threshold (e.g. < 70%)
low_scorers <- df %>% 
  filter(score < 0.7) %>% select(ID, score)

num_low_scorers <- count(low_scorers)

# Identify percentage of right test items
r <- data.frame(colSums(df[,2:11]) / 1000)
names(r) <- "percent_correct"

# Bar plot to show rate of correct answer for each test item
my_colors <- paletteer_d("colorBlindness::paletteMartin")
b <- ggplot(r, aes(x=rownames(r), y=percent_correct, 
                   fill=as.factor(rownames(r)))) +
  geom_bar(stat="identity") +
  scale_fill_paletteer_d("colorBlindness::paletteMartin", name="Test Item")

# Show bar plot
b
