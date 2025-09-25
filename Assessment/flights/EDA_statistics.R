head(df)
dataMain <- read.csv("airlines_flights_data.csv")
head(dataMain)
str(dataMain)
summary(dataMain)
dim(dataMain)
# convert categorical variables to factors
dataMain$airline <- as.factor(dataMain$airline)
dataMain$source_city <- as.factor(dataMain$source_city)
dataMain$destination_city <- as.factor(dataMain$destination_city)
dataMain$departure_time <- as.factor(dataMain$departure_time)
dataMain$arrival_time <- as.factor(dataMain$arrival_time)
dataMain$stops <- as.factor(dataMain$stops)
dataMain$class <- as.factor(dataMain$class)
str(dataMain)
# check what levels the categorical variables have
categorical_vars <- c("airline", "source_city", "departure_time", 
                      "stops", "arrival_time", "destination_city", "class")
lapply(dataMain[categorical_vars], levels)
str(dataMain)
# to conduct the analysis efficiently, first classify the variables into three types
nominal_vars <- c("airline", "source_city", "flight","destination_city")
ordinal_vars <- c("departure_time", "arrival_time", "stops", "class")  
continuous_vars <- c("price", "duration", "days_left")
# nominal variables
dataMain[nominal_vars] <- lapply(dataMain[nominal_vars], as.factor)
#continuou
time_levels <- c("Early_Morning", "Morning", "Afternoon", "Evening", "Night", "Late_Night")
dataMain$departure_time <- factor(dataMain$departure_time, levels = time_levels, ordered = TRUE)
dataMain$arrival_time <- factor(dataMain$arrival_time, levels = time_levels, ordered = TRUE)
#seat class order (considering price correlation)
dataMain$class <- factor(dataMain$class, levels = c("Economy", "Business"), ordered = TRUE)
# number of stops
dataMain$stops <- factor(dataMain$stops, levels = c("zero", "one", "two_or_more"), ordered = TRUE)
str(dataMain)
summary(dataMain)

# ordinal descriptive statistics analysis
for (var in ordinal_vars) {
  cat("\n---", var, "---\n")
  #freq
  freq_table <- table(dataMain[[var]])
  print(freq_table)
  # median
  numeric_var <- as.numeric(dataMain[[var]])
  median_pos <- median(numeric_var, na.rm = TRUE)
  median_level <- levels(dataMain[[var]])[round(median_pos)]
  cat("median:", median_level, "\n")
  #quartile
  quartiles <- quantile(numeric_var, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  q1_level <- levels(dataMain[[var]])[round(quartiles[1])]
  q3_level <- levels(dataMain[[var]])[round(quartiles[3])]
  cat("1quart:", q1_level, "3quart:", q3_level, "\n")
  # mode
  cat("mode:", names(freq_table)[which.max(freq_table)], "\n")
}

# visualizing 4 variables
library(ggplot2)
install.packages("gridExtra")
library(gridExtra)

# detailed statistics by ordinal variable + visualization function

calculate_ordinal_stats <- function(data, var_name) {
  freq_table <- table(data[[var_name]])
  prop_table <- prop.table(freq_table) * 100
  mode_val <- names(freq_table)[which.max(freq_table)]
  
  numeric_var <- as.numeric(data[[var_name]])
  median_pos <- median(numeric_var, na.rm = TRUE)
  median_level <- levels(data[[var_name]])[round(median_pos)]
  
  percentiles <- quantile(numeric_var, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  q1_level <- levels(data[[var_name]])[round(percentiles[1])]
  q3_level <- levels(data[[var_name]])[round(percentiles[3])]
  
  list(
    freq_table = freq_table,
    prop_table = prop_table,
    mode_val = mode_val,
    median_level = median_level,
    q1_level = q1_level,
    q3_level = q3_level
  )
}

# common plot functions
create_ordinal_plot_with_colors <- function(data, var_name, colors) {
  stats <- calculate_ordinal_stats(data, var_name)
  
  plot_data <- data.frame(
    category = names(stats$freq_table),
    frequency = as.numeric(stats$freq_table),
    percentage = as.numeric(stats$prop_table)
  )
  
  ggplot(plot_data, aes(x = category, y = frequency, fill = category)) +
    scale_fill_manual(values = colors) +
    geom_bar(stat = "identity", alpha = 1.0) +
    guides(fill = FALSE) +
    geom_text(aes(label = frequency), vjust = -0.3, size = 3) +
    geom_text(aes(label = paste0(round(percentage, 1), "%")), 
              vjust = 1.5, size = 3, color = "darkblue") +
    labs(title = paste(var_name, "Distribution (ordered)"),
         subtitle = paste("Mode:", stats$mode_val, "| Median:", stats$median_level,
                          "| Q1:", stats$q1_level, "| Q3:", stats$q3_level),
         x = var_name, y = "Frequency") +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
      plot.title = element_text(size = 12, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "darkred")
    )
}

# color definition
departure_colors <- c("Afternoon" = "#9c27b0", "Early_Morning" = "#303f9f", 
                      "Evening" = "#3f51b5", "Late_Night" = "#e1bee7",
                      "Morning" = "#1a237e", "Night" = "#5c6bc0")

arrival_colors <- c("Afternoon" = "#9c27b0", "Early_Morning" = "#303f9f", 
                    "Evening" = "#3f51b5", "Late_Night" = "#e1bee7",
                    "Morning" = "#1a237e", "Night" = "#5c6bc0")

stops_colors <- c("zero" = "#27ae60", "one" = "#f39c12", "two_or_more" = "#e74c3c")

class_colors <- c("Economy" = "#3498db", "Business" = "#9b59b6")


create_ordinal_plot_with_colors(dataMain, "departure_time", departure_colors)
create_ordinal_plot_with_colors(dataMain, "arrival_time", arrival_colors)
create_ordinal_plot_with_colors(dataMain, "stops", stops_colors)
create_ordinal_plot_with_colors(dataMain, "class", class_colors)


# nominal variable analysis (airline, flight, source_city, destination_city)
nominal_vars <- c("airline", "source_city", "flight", "destination_city")
for(var in nominal_vars) {
  cat("\n---", var, " ---\n")
  print(table(dataMain[[var]]))
  cat("Mode:", names(sort(table(dataMain[[var]]), decreasing = TRUE))[1], "\n")
}

install.packages("moments")
library(moments)


# defining continuous analysis ("price", "duration", "days_left")
continuous_vars <- c("price", "duration", "days_left")
for(var in continuous_vars) {
  cat("\n--- ", var, " ---\n")
  
  # basic statistics
  cat("Mean:", mean(dataMain[[var]], na.rm = TRUE), "\n")
  cat("Median:", median(dataMain[[var]], na.rm = TRUE), "\n")
  cat("SD:", sd(dataMain[[var]], na.rm = TRUE), "\n")
  cat("Min:", min(dataMain[[var]], na.rm = TRUE), "\n")
  cat("Max:", max(dataMain[[var]], na.rm = TRUE), "\n")
  
  # Quartiles
  quartiles <- quantile(dataMain[[var]], na.rm = TRUE)
  print(quartiles)
  
  # distribution shape
  library(moments)
  cat("Skewness:", skewness(dataMain[[var]], na.rm = TRUE), "\n")
  cat("kurtosis:", kurtosis(dataMain[[var]], na.rm = TRUE), "\n")
}

summary(dataMain[continuous_vars])
describe(dataMain[continuous_vars])

#______ install.packages-----------------
install.packages("viridis")
library(viridis)
install.packages("psych")
library(psych)
#______ install.packages-----------------


colors <- viridis(3)

# defining continuous analysi hist
hist(dataMain$price, main="Price Distribution", 
     col = colors[1], border = "white")
hist(dataMain$duration, main="Duration Distribution", 
     col = colors[2], border = "white") 
hist(dataMain$days_left, main="Days Left Distribution",
     col = colors[3], border = "white")

# defining continuous analysi boxplot
boxplot(dataMain$price, main="Price Boxplot", col = colors[1])
boxplot(dataMain$duration, main="Duration Boxplot", col = colors[2])
boxplot(dataMain$days_left, main="Days Left Boxplot", col = colors[3])

# detecting outliers using the continuous IQR method
detect_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  outliers <- x[x < lower_bound | x > upper_bound]
  return(length(outliers))
}
install.packages("ggplot2")
install.packages("dplyr") 
install.packages("scales")
library(ggplot2)
library(dplyr)
library(scales)


one_stop_flights <- dataMain %>%
  filter(stops == 'one')

one_stop_flights <- one_stop_flights %>%
  mutate(route = paste(source_city, "->", destination_city))


for(var in continuous_vars) {
  cat(var, "detect_outliers:", detect_outliers(dataMain[[var]]), "\n")
}

vistara_indigo_flights <- dataMain %>%
  filter(airline %in% c("Vistara", "Indigo"))


vistara_indigo_sample <- vistara_indigo_flights %>%
  slice_sample(n = 5000)

ggplot(vistara_indigo_sample, aes(x = days_left, y = price, color = airline)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", se = FALSE) +
  scale_y_log10(labels = scales::comma) +
  labs(
    title = "Pricing strategies: Vistara vs Indigo",
    subtitle = "Sample of 5,000 flights",
    x = "Days Left",
    y = "Price (Log Scale)"
  ) +
  theme_minimal()

ggplot(vistara_indigo_sample, aes(x = days_left, y = price, color = airline)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", se = FALSE) +
  scale_y_log10(labels = scales::comma) +
  labs(
    title = "Pricing strategies: Vistara vs Indigo",
    subtitle = "Sample of 5,000 flights",
    x = "Days Left",
    y = "Price (Log Scale)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )
 
vistara_indigo_flights <- dataMain %>%
  filter(airline %in% c("Vistara", "Indigo"))

any(is.na(dataMain))
colSums(is.na(dataMain))
install.packages("car")
library(car)
library(corrplot)
# number_vars
numeric_vars <- dataMain %>%
  select(price, duration, days_left)
cor_matrix <- cor(numeric_vars)
corrplot(cor_matrix, method = "number", type = "upper",
         title = "Correlation Heatmap", mar = c(0,0,1,0))

#========================================================
# 1_Hypothesis
#=========================================================
# 

library(dplyr)
dataMain <- dataMain %>%
  mutate(
    time_category = ifelse(departure_time %in% c("Morning", "Evening"), "PrimeTime", "OffPeak")
  )

t_test_result <- t.test(price ~ time_category, 
                        data = dataMain, 
                        alternative = "greater")

print(t_test_result)


#========================================================
# 2_Hypothesis
#=========================================================
# 'Morning' and 'Evening' are classified as 'PrimeTime', and the rest are classified as 'OffPeak'.

dataMain <- dataMain %>%
  mutate(time_category = ifelse(departure_time %in% c("Morning", "Evening"), "PrimeTime", "OffPeak"))

# factor chage
dataMain$time_category <- as.factor(dataMain$time_category)
table(dataMain$time_category)

leveneTest(price ~ time_category, data = dataMain)

hypothesis1_result <- t.test(price ~ time_category, data = dataMain, alternative = "less")

print("Hypothesis 1: Independent t-test final result:")
print(hypothesis1_result)

mean_prices <- dataMain %>%
  group_by(time_category) %>%
  summarise(mean_price = mean(price))
print(mean_prices)

cat("\n--- Summary ---\n")
cat("t-statistic:", hypothesis1_result$statistic, "\n")
cat("Degrees of Freedom (df):", hypothesis1_result$parameter, "\n")
cat("p-value:", hypothesis1_result$p.value, "\n")
cat("---------------------\n")

#==========================  
# 1_Hypothesis viasualize

library(ggplot2)

# Visualize price distribution by time_category as a boxplot
ggplot(dataMain, aes(x = time_category, y = price, fill = time_category)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) + # There are too many outliers, so we'll hide them for a moment.
  
  # Add the average value of each group as a red dot using stat_summary
  stat_summary(fun = mean, geom = "point", shape = 23, size = 4, fill = "red") +
  
  # Zoom in on the boxplot by adjusting the y-axis scale (possible since we hid the outliers)
  coord_cartesian(ylim = quantile(dataMain$price, c(0, 0.95))) + # Set the y-axis range excluding the top 5% outliers
  
  scale_y_continuous(labels = scales::comma) + # Add commas to y-axis numbers
  
  labs(
    title = "Prime Time vs. Off-Popular Time Price Distribution Comparison",
    subtitle = "The red dots represent the average price for each group",
    x = "Time Category",
    y = "Price"
  ) +
  theme_minimal() +
  guides(fill = "none") # Legend is unnecessary, so remove it

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++=

#========================================================
# 3_Hypothesis
#=========================================================

ggplot(dataMain, aes(x = departure_time, y = price, color = source_city, group = source_city)) +
  stat_summary(fun = mean, geom = "line", size = 1) + # Draw a line to show the average price by time zone for each city.
  stat_summary(fun = mean, geom = "point", size = 2) + # Display the mean point as a dot
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Average price change by departure city and time zone (interactive plot)",
    subtitle = "If the lines are not parallel, there is a high probability that an interaction effect exists",
    x = "Departure Time",
    y = "Mean Price",
    color = "Source City"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Two-way ANOVA
hypothesis2_aov <- aov(price ~ source_city * departure_time, data = dataMain)
summary(hypothesis2_aov)
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++=


#========================================================
# 4_Hypothesis _Departure time + Arrival time + Seat class 3-way ANOVA
#=========================================================
#
hypothesis3_full <- aov(price ~ departure_time * arrival_time * class, data = dataMain)
summary(hypothesis3_full)

summary(hypothesis3_full)

ggplot(dataMain, aes(x=departure_time, y=price, color=class)) +
  geom_point(alpha=0.3) +
  facet_wrap(~arrival_time) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8)) +
  scale_y_log10()

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++=

#========================================================
# 5_Hypothesis
#=========================================================

# Run a two-way ANOVA using the aov() function.
# price ~ airline stops tells R to verify that:
# 1. Main effect of airline on price
# 2. Main effect of stops on price
# 3. Interaction effect of airline and stops on price

# Visualizing price distribution by airline and stop using boxplots
ggplot(dataMain, aes(x = airline, y = price, fill = stops)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  scale_y_log10(labels = scales::comma) +
  labs(
    title = "Price distribution by airline and number of stops",
    subtitle = "Exploring whether airline pricing strategies vary depending on direct/transit",
    x = "Airline",
    y = "Airline Ticket Price (Price, Log Scale)",
    fill = "Number of Stops"
    )
  theme_minimal() theme(axis.text.x = element_text(angle = 45, hjust = 1))
        

hypothesis4_aov_result <- aov(price ~ airline * stops, data = dataMain)
print("Hypothesis 4: Two-way ANOVA results")
summary(hypothesis4_aov_result)



#========================================================
# 6_Hypothesis
#=========================================================
# Running a linear regression model (ANCOVA) including interaction terms
# price ~ days_left * airline The model verifies:
# 1. Main effect of days_left
# 2. Main effect of airline (average price difference between airlines)
# 3. days_left:airline interaction effect (whether the slope of days_left differs by airline)

library(ggplot2)
library(dplyr)

data_sample_all_airlines <- dataMain %>%
  slice_sample(n = 20000)

ggplot(data_sample_all_airlines, aes(x = days_left, y = price, color = airline)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "loess", se = FALSE, span = 0.8) +
  scale_y_log10(labels = scales::comma) +
  labs(
    title = "Comparing pricing strategies across airlines based on booking time",
    subtitle = "Premium vs. Low-cost Patterns by airline group",
    x = "Days Left",
    y = "Price, Log Scale",
    color = "Airline"
  ) +
  theme_minimal()

hypothesis5_lm_full <- lm(price ~ days_left * airline, data = dataMain)
print("Hypothesis 5: ANCOVA final results (all airlines)")
anova(hypothesis5_lm_full)



#========================================================
# 7_Hypothesis
#=========================================================

library(dplyr)

if (!"route" %in% names(dataMain)) {
  dataMain <- dataMain %>%
    mutate(route = paste(source_city, "->", destination_city))
  dataMain$route <- as.factor(dataMain$route)
}
print("Starting ANOVA analysis")
hypothesis6_aov_full <- aov(price ~ route * class, data = dataMain)
print("Hypothesis 6: Two-way ANOVA final results (30 routes in total)")
summary(hypothesis6_aov_full)

premium_by_route <- dataMain %>%
  group_by(route, class) %>%
  summarise(mean_price = mean(price)) %>%
  tidyr::pivot_wider(names_from = class, values_from = mean_price) %>%
  mutate(premium = Business - Economy) %>%
  filter(!is.na(premium)) %>%
  arrange(desc(premium)) 

print("Top 5 routes with the highest Business Premium")
print(head(premium_by_route, 5))

print('Bottom 5 routes with the lowest Business Premium')
print

representative_routes <- c("Delhi -> Mumbai", "Bangalore -> Delhi", "Kolkata -> Chennai", "Chennai -> Hyderabad")
representative_data <- dataMain %>%
  filter(route %in% representative_routes)

ggplot(representative_data, aes(x = route, y = price, fill = class)) +
  geom_boxplot() +
  scale_y_log10(labels = scales::comma) +
  labs(
    title = "Comparison of Business Class Premium Prices by Route ",
    subtitle = "?",
    x = "main",
    y = "price"
  )


# =========================================================================
# Hypothesis 8: 
# =========================================================================

library(dplyr)

dataMain <- dataMain %>%
  mutate(
    time_category = ifelse(departure_time %in% c("Morning", "Evening"), "PrimeTime", "OffPeak")
  )
dataMain <- dataMain %>%
  mutate(
    airline_type = ifelse(airline %in% c("Vistara", "Air India"), "Premium", "Low-Cost")
  )

contingency_table_8 <- table(dataMain$airline_type, dataMain$time_category)
print(contingency_table_8)

hypothesis8_chisq <- chisq.test(contingency_table_8)
print(hypothesis8_chisq)

#++++++++++++
# 8_view

library(ggplot2)

ggplot(dataMain, aes(x = time_category, fill = airline_type)) +
  geom_bar(position = "fill") + 
  scale_y_continuous(labels = scales::percent) + 
  scale_fill_manual(values = c("Low-Cost" = "skyblue", "Premium" = "navy")) +
  labs(
    title = "Comparison of flight share by airline class by time zone",
    subtitle = "PrimeTime have a higher share in",
    x = "Time Category",
    y = "Proportion of Flights",
    fill = "Airline Type"
  ) +
  theme_minimal()
  

++++++++++++++++++++++++++++
  
# Create a full model to predict price
  
full_model <- lm(price ~ airline + class + stops + departure_time + 
                     arrival_time + source_city + destination_city +
                     duration + days_left, 
                   data = dataMain)
stepwise_model <- step(full_model, direction = "both", trace = 0)
summary(stepwise_model)
print(names(stepwise_model$coefficients))

coef_table <- summary(stepwise_model)$coefficients
coef_df <- as.data.frame(coef_table)
coef_df$variable <- rownames(coef_df)

library(dplyr)
coef_df_sorted <- coef_df %>%
  filter(variable != "(Intercept)") %>%
  mutate(t_abs = abs(`t value`)) %>%
  arrange(desc(t_abs))

ggplot(head(coef_df_sorted, 10), aes(x = reorder(variable, t_abs), y = t_abs)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() + # Flip coordinates to make a horizontal bar plot
  labs(
    title = "Top 10 Key Factors Influencing Airline Ticket Price",
    subtitle = "Relative importance based on absolute t-value",
    x = "Predictor Variable",
    y = "Relative Importance (Absolute t-value)"
  ) +
  theme_minimal()

