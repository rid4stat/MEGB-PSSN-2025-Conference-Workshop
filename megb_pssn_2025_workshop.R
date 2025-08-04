# Load required packages
library(nlme)      # For Orthodont dataset
library(ggplot2)   # For plotting
library(dplyr)     # For data summarization

# Longitudinal data examples


library(nlme); library(lme4)
library(ggplot2)

# Example 1: Orthodont


# Load Orthodont dataset
data(Orthodont, package="nlme")

# Calculate mean distance by age and sex
mean_data <- Orthodont %>%
  group_by(age, Sex) %>%
  summarise(mean_distance = mean(distance), .groups = "drop")

# Create the plot
ggplot(Orthodont, aes(x = age, y = distance, color = Sex, group = Subject)) +
  geom_line(alpha = 0.4, size = 0.5) +  # Individual subject trajectories (fainter)
  geom_point(size = 1.5) +              # Points for individual observations
  geom_line(data = mean_data, aes(y = mean_distance, group = Sex, linetype = Sex),
            size = 1.2, alpha = 0.9) +  # Mean line for each sex
  scale_color_manual(values = c("Male" = "#1f77b4", "Female" = "#ff7f0e")) +  # Custom colors
  scale_linetype_manual(values = c("Male" = "solid", "Female" = "dashed")) +  # Distinguish mean lines
  labs(title = "Facial Growth Trajectories (Orthodont)",
       x = "Age (years)", 
       y = "Distance (mm)",
       color = "Sex", linetype = "Sex") +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "top",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

# Example 2: sleepstudy
# Load sleepstudy dataset
data(sleepstudy, package="lme4")

# Calculate mean reaction time by day
mean_data <- sleepstudy %>%
  group_by(Days) %>%
  summarise(mean_reaction = mean(Reaction), .groups = "drop")

# Create the plot
ggplot(sleepstudy, aes(x = Days, y = Reaction, group = Subject)) +
  geom_line(alpha = 0.3, size = 0.5, color = "#1f77b4") +  # Individual trajectories (fainter, blue)
  geom_point(size = 1.5, alpha = 0.6, color = "#1f77b4") +  # Points for individual observations
  geom_line(data = mean_data, aes(y = mean_reaction, group = 1), 
            color = "black", size = 1.2, linetype = "solid") +  # Mean line
  labs(title = "Reaction Time under Sleep Deprivation",
       x = "Days of Sleep Deprivation",
       y = "Reaction Time (ms)") +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.position = "none"  # Remove legend since there's no grouping variable
  )



# Modelling

lmeFit <- lme(distance ~ age + age:Sex, data = Orthodont,
              random = ~ age | Subject)
summary(lmeFit)


# log-likelihood evolution plot

# Load required package
library(ggplot2)

# Sample OOB error data
oob_errors <- c(3.9775408, 0.4726755, 0.2454573, 0.1985866, 0.1816356, 0.1784993, 
                0.1772902, 0.1759192, 0.1738428, 0.1718138, 0.1721533, 0.1723602, 
                0.1721098, 0.1730844, 0.1729525, 0.1731552, 0.1733615, 0.1735499, 
                0.1738155, 0.1736841, 0.1735378, 0.1739004, 0.1738777, 0.1739795, 
                0.1740805, 0.1744185, 0.1740826, 0.1738290, 0.1739080, 0.1738939)

# Prepare data frame
df <- data.frame(
  Iteration = 1:length(oob_errors),
  OOB_Error = oob_errors
)

# Calculate initial and final values
initial_error <- oob_errors[1]
final_error <- tail(oob_errors, 1)
percent_reduction <- 100 * (initial_error - final_error) / initial_error

# Plot with ggplot2
ggplot(df, aes(x = Iteration, y = OOB_Error)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 2) +
  geom_hline(yintercept = initial_error, linetype = "dashed", color = "red") +
  geom_hline(yintercept = final_error, linetype = "dashed", color = "darkgreen") +
  geom_point(aes(x = 1, y = initial_error), color = "red", size = 3) +
  geom_point(aes(x = length(oob_errors), y = final_error), color = "darkgreen", size = 3) +
  annotate("text", x = 1.5, y = initial_error + 0.3, label = "GBM Start: 3.98", color = "red", hjust = 0) +
  annotate("text", x = length(oob_errors) - 5, y = final_error - 0.1, 
           label = paste0("MEGB Final: ", round(final_error, 3)), color = "darkgreen", hjust = 0) +
  annotate("text", x = length(oob_errors)/2, y = initial_error - 0.5, 
           label = paste0("Error Reduction: ", round(percent_reduction, 2), "%"), fontface = "bold") +
  labs(title = "Evolution of OOB Error: GBM vs. MEGB",
       subtitle = "Significant reduction in out-of-bag error over MEGB iterations",
       y = "Out-of-Bag Error",
       x = "Iteration") +
  theme_bw(base_size = 14)


#####

library(cranlogs)
library(ggplot2)
library(dplyr)

plot_megb_downloads <- function(period = c("daily", "monthly")) {
  period <- match.arg(period)
  
  # Get last 1 year of daily downloads
  data <- cran_downloads("MEGB", from = Sys.Date() - 180, to = Sys.Date())
  
  if (nrow(data) == 0) {
    stop("No download data found for the 'MEGB' package. Make sure it's available on CRAN.")
  }
  
  if (period == "monthly") {
    data <- data %>%
      mutate(month = format(as.Date(date), "%Y-%m")) %>%
      group_by(month) %>%
      summarise(avg_downloads = mean(count)) %>%
      ungroup()
    
    ggplot(data, aes(x = as.Date(paste0(month, "-01")), y = avg_downloads)) +
      geom_col(fill = "steelblue") +
      labs(title = "Monthly Average Downloads of MEGB Package",
           x = "Month", y = "Average Daily Downloads") +
      theme_minimal()
  } else {
    ggplot(data, aes(x = as.Date(date), y = count)) +
      geom_line(color = "darkgreen") +
      labs(title = "Daily Downloads of MEGB Package",
           x = "Date", y = "Downloads") +
      theme_minimal()
  }
}

plot_megb_downloads("monthly")
