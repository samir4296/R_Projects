library(dplyr)
library(ROSE)
library(readxl)

dataframe <- read_excel("C:/AIUB/2025/2nd/rStudio/Midterm_Dataset_Section(A).xlsx")
dataframe

any(is.na(dataframe))
sum(is.na(dataframe))
colSums(is.na(dataframe))

dataframe_mean <- dataframe
for (col in names(dataframe_mean)) {
  if (is.numeric(dataframe_mean[[col]])) {
    dataframe_mean[[col]][is.na(dataframe_mean[[col]])] <- mean(dataframe_mean[[col]], na.rm = TRUE)
  } else {
    dataframe_mean[[col]][is.na(dataframe_mean[[col]])] <- get_mode(dataframe_mean[[col]])
  }
}

dataframe_median <- dataframe
for (col in names(dataframe_median)) {
  if (is.numeric(dataframe_median[[col]])) {
    dataframe_median[[col]][is.na(dataframe_median[[col]])] <- median(dataframe_median[[col]], na.rm = TRUE)
  } else {
    dataframe_median[[col]][is.na(dataframe_median[[col]])] <- get_mode(dataframe_median[[col]])
  }
}

print(colSums(is.na(dataframe_mean)))
print(colSums(is.na(dataframe_median)))

get_mode <- function(x) {
  uniq_vals <- na.omit(unique(x))
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}

dataframe_mode <- dataframe
for (col in names(dataframe_mode)) {
  mode_value <- get_mode(dataframe_mode[[col]])
  dataframe_mode[[col]][is.na(dataframe_mode[[col]])] <- mode_value
}

colSums(is.na(dataframe_mode))

na_counts <- colSums(is.na(dataframe))
barplot(na_counts,
        main = "Missing Values Count per Column",
        xlab = "Columns",
        ylab = "Missing Values",
        col = "black",
        las = 2)

handle_outliers_iqr <- function(data) {
  for (col_name in names(data)) {
    if (is.numeric(data[[col_name]])) {
      Q1 <- quantile(data[[col_name]], 0.25, na.rm = TRUE)
      Q3 <- quantile(data[[col_name]], 0.75, na.rm = TRUE)
      IQR <- Q3 - Q1
      lower_bound <- Q1 - 1.5 * IQR
      upper_bound <- Q3 + 1.5 * IQR
      data[[col_name]][data[[col_name]] < lower_bound | data[[col_name]] > upper_bound] <- NA
      data[[col_name]][is.na(data[[col_name]])] <- median(data[[col_name]], na.rm = TRUE)
    }
  }
  return(data)
}

dataframe_clean <- handle_outliers_iqr(dataframe)

dataframe_cat_to_num <- dataframe
dataframe_cat_to_num$person_gender <- factor(dataframe_cat_to_num$person_gender, 
                                             levels = c("female", "male"), 
                                             labels = c(0, 1))
dataframe_cat_to_num$person_education <- factor(dataframe_cat_to_num$person_education, 
                                                levels = c("High School", "Bachelor", "Master", "Associate", "Doctorate"), 
                                                labels = c(1, 2, 3, 4, 5))
dataframe_cat_to_num$person_home_ownership <- factor(dataframe_cat_to_num$person_home_ownership, 
                                                     levels = c("RENT", "OWN", "MORTGAGE"), 
                                                     labels = c(1, 2, 3))
dataframe_cat_to_num$loan_intent <- factor(dataframe_cat_to_num$loan_intent, 
                                           levels = c("PERSONAL", "EDUCATION", "MEDICAL", "HOMEIMPROVEMENT", "VENTURE", "DEBTCONSOLIDATION"), 
                                           labels = c(1, 2, 3, 4, 5, 6))
dataframe_cat_to_num$previous_loan_defaults_on_file <- factor(dataframe_cat_to_num$previous_loan_defaults_on_file, 
                                                              levels = c("Yes", "No"), 
                                                              labels = c(1, 0))
head(dataframe_cat_to_num)

num_to_cat <- dataframe
num_to_cat$loan_status <- factor(num_to_cat$loan_status, 
                                 levels = c(0,1), 
                                 labels = c("Declined","Approved")) 
num_to_cat$cb_person_cred_hist_length <- factor(num_to_cat$cb_person_cred_hist_length, 
                                                levels = c(2,3,4), 
                                                labels = c("LOW","MEDIUM","HIGH")) 
head(num_to_cat)

x <- dataframe$person_age
normalized <- (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
normalized

duplicates <- dataframe[duplicated(dataframe), ]
duplicates

duplicates_row <- unique(dataframe)
duplicates_row


top_age <- dataframe %>% filter(person_age <= 25)
head(top_age)

top_income <- dataframe %>% filter(person_income > 50000)
head(top_income)

top_exp <- dataframe %>% filter(person_emp_exp >= 5)
head(top_exp)

filter_interest <- dataframe %>% filter(loan_int_rate < 10)
head(filter_interest)

filter_credit <- dataframe %>% filter(credit_score > 700)
head(filter_credit)

filter_loan_amnt <- dataframe %>% filter(loan_amnt > 20000)
head(filter_loan_amnt)

filter_loan_percent_income <- dataframe %>% filter(loan_percent_income < 0.5)
head(filter_loan_percent_income)

filter_cred_hist <- dataframe %>% filter(cb_person_cred_hist_length >= 3)
head(filter_cred_hist)

filter_approved <- dataframe %>% filter(loan_status == 1)
head(filter_approved)

filter_prev_defaults <- dataframe %>% filter(previous_loan_defaults_on_file == "Yes")
head(filter_prev_defaults)

filter_male <- dataframe %>% filter(person_gender == "male")
head(filter_male)

filter_master <- dataframe %>% filter(person_education == "Master")
head(filter_master)

filter_rent <- dataframe %>% filter(person_home_ownership == "RENT")
head(filter_rent)

filter_medical <- dataframe %>% filter(loan_intent == "MEDICAL")
head(filter_medical)

library(readxl)
dataframe <- read_excel("C:/AIUB/2025/2nd/rStudio/Midterm_Dataset_Section(A).xlsx")
dataframe
dataframe$person_age <- as.numeric(dataframe$person_age)
dataframe$person_age[dataframe$person_age < 0 | dataframe$person_age > 100] <- NA
dataframe$person_age[is.na(dataframe$person_age)] <- median(dataframe$person_age, na.rm = TRUE)

dataframe$person_gender <- tolower(dataframe$person_gender)
dataframe$person_gender[dataframe$person_gender %in% c("malee", "feemale")] <- NA
dataframe$person_gender[is.na(dataframe$person_gender)] <- names(sort(table(dataframe$person_gender), decreasing = TRUE))[1]

dataframe$person_education[is.na(dataframe$person_education)] <- "Unknown"

dataframe$person_income <- as.numeric(dataframe$person_income)
cap <- quantile(dataframe$person_income, 0.99, na.rm = TRUE)
dataframe$person_income[dataframe$person_income > cap] <- cap
dataframe$person_income[is.na(dataframe$person_income)] <- median(dataframe$person_income, na.rm = TRUE)

dataframe$person_emp_exp <- as.numeric(dataframe$person_emp_exp)
dataframe$person_emp_exp[dataframe$person_emp_exp > 50] <- NA
dataframe$person_emp_exp[is.na(dataframe$person_emp_exp)] <- median(dataframe$person_emp_exp, na.rm = TRUE)

dataframe$person_home_ownership <- toupper(dataframe$person_home_ownership)
dataframe$person_home_ownership[dataframe$person_home_ownership %in% c("RENTT", "OOWN")] <- NA
dataframe$person_home_ownership[is.na(dataframe$person_home_ownership)] <- names(sort(table(dataframe$person_home_ownership), decreasing = TRUE))[1]

dataframe$previous_loan_defaults_on_file[is.na(dataframe$previous_loan_defaults_on_file)] <- "Unknown"

dataframe <- dataframe[!is.na(dataframe$loan_status), ]

dataframe <- filter(dataframe, !is.na(loan_status))

numeric_columns <- sapply(dataframe, is.numeric)
dataframe[numeric_columns] <- lapply(
  dataframe[numeric_columns],
  function(x) { x[is.na(x)] <- mean(x, na.rm = TRUE); x }
)

categorical_columns <- sapply(dataframe, is.character)
dataframe[categorical_columns] <- lapply(
  dataframe[categorical_columns],
  function(x) { 
    mode_value <- names(which.max(table(x)))
    x[is.na(x) | x == ""] <- mode_value
    x
  }
)

dataframe$loan_status <- as.factor(dataframe$loan_status)

cat("Before balancing:\n")
print(table(dataframe$loan_status))

set.seed(42)
target_size <- max(table(dataframe$loan_status))
balanced_data_frame <- do.call(
  rbind,
  lapply(split(dataframe, dataframe$loan_status),
         function(d) d[sample(nrow(d),
                              target_size,
                              replace = nrow(d) < target_size), ])
)

cat("\nAfter balancing:\n")
print(table(balanced_data_frame$loan_status))

library(caTools)

dataframe
set.seed(123)
split <- sample.split(dataframe$loan_status, SplitRatio = 0.7)
train_data <- subset(dataframe, split == TRUE)
test_data <- subset(dataframe, split == FALSE)
dim(train_data)
dim(test_data)

str(dataframe)
dataframe %>%
  group_by(loan_status) %>%
  summarise(
    Mean_Age = mean(person_age, na.rm = TRUE),
    Median_Age = median(person_age, na.rm = TRUE),
    SD_Age = sd(person_age, na.rm = TRUE),
    Min_Age = min(person_age, na.rm = TRUE),
    Max_Age = max(person_age, na.rm = TRUE)
  )

dataframe %>%
  group_by(loan_status) %>%
  summarise(
    Mean_Income = mean(person_income, na.rm = TRUE),
    Median_Income = median(person_income, na.rm = TRUE),
    SD_Income = sd(person_income, na.rm = TRUE),
    Min_Income = min(person_income, na.rm = TRUE),
    Max_Income = max(person_income, na.rm = TRUE)
  )

library(dplyr)

dataframe %>%
  group_by(loan_status) %>%
  summarise(avg_credit_score = mean(credit_score, na.rm = TRUE))

dataframe %>%
  group_by(person_education) %>%
  summarise(
    min_emp_exp = min(person_emp_exp, na.rm = TRUE),
    max_emp_exp = max(person_emp_exp, na.rm = TRUE),
    sd_emp_exp  = sd(person_emp_exp, na.rm = TRUE)
  )