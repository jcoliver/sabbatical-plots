# Visualization and tabulation of pre/post analysis results
# Jeff Oliver
# jcoliver@arizona.edu
# 2025-04-10

# See https://github.com/BiodiversityDataScienceCorp/Instructional-Pedagogy-Paper

library(dplyr)
library(ggplot2)
library(stringr) # For wrapping long axis labels

if(!dir.exists("output")) {
  dir.create("output")
}

# Will have four separate plots, for four types of questions
#   1. Knowledge of pedagogical best practices, especially in regards to skills 
#      development
#   2. Knowledge of how to apply best practices for skills development
#   3. Confidence in using best practices for skills development
#   4. Confidence in developing data science materials

results <- read.csv(file = "https://raw.githubusercontent.com/BiodiversityDataScienceCorp/Instructional-Pedagogy-Paper/refs/heads/main/output/pre-post-results.csv")

# Add indicator of whether adjusted p is significant or not
results <- results %>%
  mutate(sig = adj_p < 0.05)

# Need to level things so they appear in the order we want on the plot
# Leveling categories so knowledge panels (2) show up a top and middle and 
# confidence panel shows up at the bottom
# results <- results %>%
#   mutate(question_category = factor(x = question_category,
#                                     levels = c("Pedagogy knowledge",
#                                                "Skills development knowledge",
#                                                "Skills development confidence",
#                                                "Data science confidence")))

# Leveling questions so low-numbered questions (e.g. Q09) are at top, instead 
# of bottom
results <- results %>%
  mutate(question_id = factor(x = question_id,
                              levels = rev(unique(question_id))))

# Want to output one plot per question_category; we create a function to ensure 
# plot parameters are consistent across different plots.
plot_pre_post <- function(results_to_plot) {
  pre_post_plot <- ggplot(data = results_to_plot, 
                          mapping = aes(y = question_id)) +
    geom_errorbar(mapping = aes(xmin = mean_pre, 
                                xmax = mean_post,
                                color = sig), width = 0) +
    geom_point(mapping = aes(x = mean_pre,
                             color = sig), 
               shape = 21, size = 3, fill = "#FFFFFF") +
    geom_point(mapping = aes(x = mean_post,
                             color = sig), 
               shape = 19, size = 3) +
    # Using named vector to ensure colors are correct, even for plots that only
    # have all significant or all non-significant results
    scale_color_manual(values = c("FALSE" = "#B0B0B0", 
                                  "TRUE" = "#000000")) +
    scale_y_discrete(breaks = results_to_plot$question_id,
                     labels = stringr::str_wrap(results_to_plot$question_text, 
                                                width = 50)) +
    scale_x_continuous(limits = c(1, 5)) +
    labs(x = "Mean response",
         y = NULL) +
    theme_bw() +
    theme(axis.text = element_text(size = 10),
          legend.position = "none")# ,
}

# Pull out unique values of the question categories; want one plot per category
question_categories <- sort(unique(results$question_category))

# Iterate over all the categories, filtering results to category of choice, 
# making the plot, and saving the plot to png.
lapply(X = question_categories,
       FUN = function(x) {
         filtered_results <- results %>%
           filter(question_category == x)
         plot <- plot_pre_post(filtered_results)
         filename <- paste0("output/",
                            gsub(pattern = " ",
                                 replacement = "-",
                                 x = tolower(x)),
                            ".png")
         ggsave(filename = filename,
                plot = plot,
                height = 2.5,
                width = 6.5,
                units = "in")
       })
