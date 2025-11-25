# =======================================================
# Project: MCST1063 Statistics Project
# =======================================================

library(ggplot2)
library(dplyr)
library(scales) 
library(readxl)

# 2. Load and Clean Data 
data <- read_excel("/Users/dengyuhang/R_projects/MCST1063_202526_Cleaned_data.xlsx")

# Rename columns for easier understanding
colnames(data)[1] <- "Gender"
colnames(data)[3] <- "Activity_Level"
colnames(data)[4] <- "Smoking_Status"
colnames(data)[5] <- "Diet_Type"
colnames(data)[6] <- "Student_Status"
colnames(data)[16] <- "Pulse_Rate" # Assuming column 16 is pulse rate

# Clean Diet Type labels (Shorten long text)
data$Diet_Type <- ifelse(grepl("semi", data$Diet_Type), "Semi-Veg", 
                         ifelse(grepl("non", data$Diet_Type), "Non-Veg", "Vegetarian"))

# Reorder Activity Level logically
data$Activity_Level <- factor(data$Activity_Level, levels = c("low", "moderate", "high"))

# =======================================================
# CATEGORICAL DATA ANALYSIS
# =======================================================

analyze_categorical <- function(dataset, column_name, plot_title, type = "bar") {
  
  # 1. Calculate Statistics
  stats <- dataset %>%
    count(!!sym(column_name)) %>%
    mutate(
      Proportion = n / sum(n),
      Label = scales::percent(Proportion, accuracy = 0.1) # e.g. "51.5%"
    )
  
  # 2. Print Table to Console (Copy these numbers to your report!)
  print(paste(">>> Statistics for:", plot_title))
  print(stats)
  print("------------------------------------------------")
  
  # 3. Generate Plot
  if (type == "pie") {
    # Pie Chart Style
    p <- ggplot(stats, aes(x = "", y = Proportion, fill = !!sym(column_name))) +
      geom_bar(stat = "identity", width = 1, color = "white") +
      coord_polar("y", start = 0) +
      theme_void() +
      geom_text(aes(label = Label), position = position_stack(vjust = 0.5), 
                size = 5, fontface = "bold", color = "white") +
      labs(title = plot_title, fill = column_name) +
      scale_fill_brewer(palette = "Set2")
    
  } else {
    # Bar Chart Style
    p <- ggplot(stats, aes(x = !!sym(column_name), y = Proportion, fill = !!sym(column_name))) +
      geom_bar(stat = "identity", width = 0.7) +
      geom_text(aes(label = Label), vjust = -0.5, size = 4, fontface = "bold") +
      scale_y_continuous(labels = scales::percent_format()) +
      labs(title = plot_title, y = "Percentage", x = "") +
      theme_minimal() +
      theme(legend.position = "none", 
            axis.text.x = element_text(angle = 0, hjust = 0.5, size = 11)) +
      scale_fill_brewer(palette = "Paired")
  }
  
  return(p)
}

# --- Generate Plots ---

# Figure 3.1: Gender (Pie Chart)
p1 <- analyze_categorical(data, "Gender", "Figure 1: Distribution of Gender", type = "pie")
print(p1)

# Figure 3.2: Student Status (Pie Chart)
p2 <- analyze_categorical(data, "Student_Status", "Figure 2: Student Status", type = "pie")
print(p2)

# Figure 3.3: Physical Activity (Bar Chart)
p3 <- analyze_categorical(data, "Activity_Level", "Figure 3: Physical Activity Levels", type = "bar")
print(p3)

# Figure 3.4: Diet Type (Bar Chart)
p4 <- analyze_categorical(data, "Diet_Type", "Figure 4: Dietary Habits", type = "bar")
print(p4)

# BOXPLOT

# 1. Print Pulse Rate Statistics (Mean/Median) to Console
print(">>> Summary Statistics: Pulse Rate by Gender")
pulse_summary <- data %>%
  group_by(Gender) %>%
  summarise(
    Count = n(),
    Mean = mean(Pulse_Rate, na.rm = TRUE),
    Median = median(Pulse_Rate, na.rm = TRUE),
    SD = sd(Pulse_Rate, na.rm = TRUE),
    IQR = IQR(Pulse_Rate, na.rm = TRUE)
  )
print(pulse_summary)

# 2. Generate Boxplot
# Shows Median (Black line) and Mean (Red Diamond)
p5 <- ggplot(data, aes(x = Gender, y = Pulse_Rate, fill = Gender)) +
  stat_boxplot(geom = "errorbar", width = 0.2) + # Whiskers caps
  geom_boxplot(width = 0.5, alpha = 0.8, outlier.colour = "red", outlier.shape = 8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "darkred") + # Mean point
  labs(
    title = "Figure 5: Pulse Rate Distribution by Gender",
    subtitle = "Boxplot showing Median (line) and Mean (red point)",
    x = "Gender",
    y = "Pulse Rate (bpm)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(face = "bold")
  ) +
  scale_fill_brewer(palette = "Pastel1")

print(p5)

