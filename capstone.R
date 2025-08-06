library(ggplot2)
library(dplyr)
library(reshape2)

# Load the dataset
df <- read.csv("anxiety_attack_dataset.csv")

# 1. Age Distribution
ggplot(df, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Age Distribution", x = "Age", y = "Count")

# 2. Gender Proportion
ggplot(df, aes(x = Gender, fill = Gender)) +
  geom_bar() +
  labs(title = "Gender Proportion", x = "Gender", y = "Count")

# 3. Sleep Hours vs Anxiety Severity
ggplot(df, aes(x = Sleep.Hours, y = Severity.of.Anxiety.Attack..1.10.)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Sleep Hours vs Anxiety Severity", x = "Sleep Hours", y = "Anxiety Severity")

# 4. Caffeine Intake vs Anxiety Severity
ggplot(df, aes(x = Caffeine.Intake..mg.day., y = Severity.of.Anxiety.Attack..1.10.)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Caffeine Intake vs Anxiety Severity", x = "Caffeine Intake (mg/day)", y = "Anxiety Severity")

# 5. Alcohol Consumption vs Anxiety Severity
ggplot(df, aes(x = factor(Alcohol.Consumption..drinks.week.), y = Severity.of.Anxiety.Attack..1.10.)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Alcohol Consumption vs Anxiety Severity", x = "Alcohol Drinks per Week", y = "Anxiety Severity")

# 6. Smoking Impact on Anxiety Severity
ggplot(df, aes(x = Smoking, y = Severity.of.Anxiety.Attack..1.10., fill = Smoking)) +
  geom_boxplot() +
  labs(title = "Smoking and Anxiety Severity", x = "Smoking Status", y = "Anxiety Severity")

# 7. Stress Level vs Anxiety Severity Heatmap
df_corr <- df %>%
  select(Stress.Level..1.10., Severity.of.Anxiety.Attack..1.10.) %>%
  cor()
melted_corr <- melt(df_corr)

ggplot(melted_corr, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  labs(title = "Stress Level vs Anxiety Severity Correlation", fill = "Correlation")

# 8. Heart Rate During Attack Distribution
ggplot(df, aes(x = Heart.Rate..bpm.during.attack.)) +
  geom_density(fill = "purple", alpha = 0.5) +
  labs(title = "Heart Rate During Anxiety Attack", x = "Heart Rate (bpm)", y = "Density")

# 9. Physical Activity vs Anxiety Severity
ggplot(df, aes(x = factor(Severity.of.Anxiety.Attack..1.10.), y = Physical.Activity..hrs.week., fill = factor(Severity.of.Anxiety.Attack..1.10.))) +
  geom_violin() +
  labs(title = "Physical Activity and Anxiety Severity", x = "Anxiety Severity", y = "Physical Activity (hrs/week)")

# 10. Diet Quality vs Anxiety Severity
ggplot(df, aes(x = factor(Diet.Quality..1.10.), y = Severity.of.Anxiety.Attack..1.10., fill = factor(Diet.Quality..1.10.))) +
  geom_boxplot() +
  labs(title = "Diet Quality and Anxiety Severity", x = "Diet Quality (1-10)", y = "Anxiety Severity")
