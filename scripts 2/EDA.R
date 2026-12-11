# Load packages
library(tidyverse)

# Create folders if they do not exist
dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)

# Check that the prepared dataset exists
dim(model_data)


# EDA No.1 Distribution of obesity categories

# Count observations in each category
class_distribution <- model_data %>%
  count(NObeyesdad) %>%
  mutate(Percentage = round(n / sum(n) * 100, 2))

print(class_distribution)

# Save the distribution table
write.csv(class_distribution,
  "results/class_distribution.csv",
  row.names = FALSE
)

# Create a bar chart
class_plot <- ggplot(
  class_distribution,
  aes(x = NObeyesdad, y = n)) +
  geom_col() +
  labs(
    title = "Distribution of Obesity Classification Levels",
    x = "Obesity classification",
    y = "Number of observations") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 45,hjust = 1))

print(class_plot)

ggsave(
  "figures/01_class_distribution.png",class_plot,width = 10,height = 6)


# EDA NO.2 Numerical variable distributions

# Select numerical predictors
numeric_data <- model_data %>%
  select(where(is.numeric))

# Produce summary statistics
numeric_summary <- summary(numeric_data)

print(numeric_summary)

# Save summary statistics
capture.output(numeric_summary,file = "results/numerical_summary.txt")

# Prepare data for histograms
numeric_long <- numeric_data %>%
  pivot_longer(cols = everything(),names_to = "Variable",values_to = "Value")

histogram_plot <- ggplot(
  numeric_long,
  aes(x = Value)) +
  geom_histogram(bins = 25) +
  facet_wrap(~ Variable,scales = "free") +
  labs(title = "Distributions of Numerical Predictors",x = "Value",y = "Frequency") +
  theme_minimal()

print(histogram_plot)

ggsave(
  "figures/02_numerical_distributions.png",
  histogram_plot,width = 11,height = 7
)


# EDA No.3 Numerical variables by obesity category

# Convert numerical variables into long format
numeric_by_class <- model_data %>%
  select(NObeyesdad, where(is.numeric)) %>%
  pivot_longer(cols = -NObeyesdad,
    names_to = "Variable",
    values_to = "Value")

# Create boxplots
boxplot_by_class <- ggplot(numeric_by_class,
  aes(x = NObeyesdad, y = Value)) +
  geom_boxplot() +
  facet_wrap( ~ Variable,scales = "free") +
  labs(
    title = "Numerical Predictors Across Classification Levels",
    x = "Obesity classification",
    y = "Value") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45,hjust = 1))

print(boxplot_by_class)

ggsave(
  "figures/03_numerical_by_class.png",boxplot_by_class,
  width = 12,height = 8
)


# EDA No.4 Categorical varibale distributions

# Select categorical predictors
categorical_data <- model_data %>%
  select(where(is.factor)) %>%
  select(-NObeyesdad)

# Create frequency tables
for (variable in names(categorical_data)) {
  cat("\nVariable:", variable, "\n")
  print(table(categorical_data[[variable]]))
}

# Convert categorical data into long format
categorical_long <- model_data %>%
  select(NObeyesdad, all_of(names(categorical_data))) %>%
  pivot_longer(cols = -NObeyesdad,names_to = "Variable",values_to = "Category"
  )

# Plot proportions within each predictor
categorical_plot <- ggplot(categorical_long,
  aes(x = Category,fill = NObeyesdad)) +
  geom_bar(position = "fill") +
  facet_wrap( ~ Variable,scales = "free_x") +
  labs(title = "Categorical Predictors by Obesity Classification",
    x = "Category",
    y = "Proportion",
    fill = "Obesity classification") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45,hjust = 1))

print(categorical_plot)

ggsave(
  "figures/04_categorical_by_class.png",
  categorical_plot,width = 13,height = 9
)


# EDA No.5 Correlation between numerical variables

# Calculate correlations between numerical predictors
correlation_matrix <- cor(numeric_data,use = "complete.obs")

print(round(correlation_matrix, 2))

# Save correlation matrix
write.csv( correlation_matrix,"results/correlation_matrix.csv")

# Convert correlation matrix into plotting format
correlation_long <- as.data.frame(as.table(correlation_matrix))

# Create correlation heatmap
correlation_plot <- ggplot(correlation_long,
  aes(x = Var1,y = Var2,fill = Freq)) +
  geom_tile() +geom_text(aes(label = round(Freq, 2))) +
  scale_fill_gradient2( low = "blue",mid = "white", high = "red",midpoint = 0,
  limits = c(-1, 1)) +
  labs(title = "Correlation Between Numerical Predictors",
    x = "",
    y = "",
    fill = "Correlation") +
  theme_minimal() +
  theme( axis.text.x = element_text(angle = 45, hjust = 1))

print(correlation_plot)

ggsave("figures/05_correlation_heatmap.png",correlation_plot, width = 9,height = 7)

