library("dplyr")
library("corrplot")
install.packages("reshape2")
library(reshape2)
library(ggplot2)
install.packages("lubridate")
library(lubridate)


#Loading Data
data1 <- read.csv("accepted_2007_to_2018Q4.csv")
nrow(data1)

set.seed(123)

sample_indices <- sample(nrow(data1), 100000)
o_data <- data1[sample_indices, ]


#Proportion comparison
# Proportion in full dataset
prop_full <- prop.table(table(data1$loan_status))
# Proportion in sampled dataset
prop_sample <- prop.table(table(o_data$loan_status))
# Combine into a data frame for easy comparison
prop_df <- data.frame(
  Status = names(prop_full),
  Full_Data = as.numeric(prop_full),
  Sampled_Data = as.numeric(prop_sample)
)
# View side-by-side
print(prop_df)



#Storing the sample
data <- o_data
View(data)


#Descriptive Analysis
str(data)
summary(data)


#Cleaning
# Step 1: Remove redundant identifier columns
# (columns named like "id", "ID", code, or having all unique values)
# Identify columns that look like IDs
id_cols <- names(data)[grepl("^id$|_id$|id_|code", tolower(names(data))) |
                         sapply(data, function(col) length(unique(col)) == nrow(data))]
id_cols
# Remove them
data <- data[ , !(names(data) %in% id_cols)]


# Step 2: Remove columns with more than 30% empty/NA values
empty_threshold <- 0.3
# Calculate proportion of missing/empty values per column
empty_cols <- sapply(data, function(col) mean(col == "" | is.na(col)))
empty_cols
# Identify and remove columns exceeding threshold
cols_to_remove_empty <- names(empty_cols[empty_cols > empty_threshold])
cols_to_remove_empty 
data <- data[ , !(names(data) %in% cols_to_remove_empty)]


# Step3: Remove numeric columns with zero variance (Only a check, doesn't remove any)
numeric_vars <- data %>% select(where(is.numeric))
# Find names of numeric columns with zero variance
zero_var_cols <- names(numeric_vars)[sapply(numeric_vars, function(x) var(x, na.rm = TRUE) == 0)]
zero_var_cols
# Drop those columns from the dataset
data <- data %>% select(-all_of(zero_var_cols))

#Step 4: Remove factor or character columns where the most common value appears in >95% of rows
sparse_cols <- sapply(data, function(x) {
  if (is.character(x) || is.factor(x)) {
    freq <- prop.table(table(x))
    return(max(freq, na.rm = TRUE) > 0.95)
  } else {
    return(FALSE)
  }
})
sparse_cols
# Drop them
data <- data %>% select(-which(sparse_cols))

#Step 5: Remove High-Cardinality Categorical Variables
# Define variables to skip from cardinality check (like date strings you'll convert later)
exclude_from_cardinality_check <- c("earliest_cr_line", "issue_d")
# Identify character or factor columns (i.e., categorical variables)
cat_vars <- names(data)[sapply(data, function(col) is.character(col) || is.factor(col))]
# Remove excluded ones
cat_vars <- setdiff(cat_vars, exclude_from_cardinality_check)
# Calculate cardinality
cardinality <- sapply(data[cat_vars], function(x) length(unique(x)))
# Identify high-cardinality ones
high_card_vars <- names(cardinality[cardinality > 50])  # Adjust threshold if needed
high_card_vars
# Drop only those high-cardinality variables (excluding intentional date strings)
data <- data[ , !(names(data) %in% high_card_vars)]


#Contextual Steps
# Step 6: Remove variables that reflect post-loan issuance behavior
post_loan_vars <- c(
  "out_prncp", "out_prncp_inv", "total_pymnt", "total_pymnt_inv",
  "total_rec_prncp", "total_rec_int", "total_rec_late_fee",
  "recoveries", "collection_recovery_fee", "last_pymnt_d",
  "last_pymnt_amnt", "last_credit_pull_d",
  "last_fico_range_high", "last_fico_range_low", "collections_12_mths_ex_med", "chargeoff_within_12_mths",
  "delinq_amnt", "num_tl_120dpd_2m", "num_tl_30dpd", "num_tl_90g_dpd_24m", "acc_now_delinq", "tot_coll_amt",
  "tot_cur_bal", "total_bal_ex_mort"
)

data <- data %>% select(-any_of(post_loan_vars))

#Step 6:  Remove Joint/Secondary Applicant Fields (Most of them already likely removed whiel removing NAs)
data <- data %>%
  select(-matches("sec|joint"))


#Step 7: Remove Redundant Variables (Subset, variant or granular components of other variables). 
redundant_vars <- c(
  "open_rv_12m", "open_rv_24m", "open_acc_6m", "open_il_12m", 
  "open_il_24m", "open_act_il", "total_rev_hi_lim", 
  "all_util", "bc_util", "il_util", "max_bal_bc", 
  "avg_cur_bal", "mo_sin_old_il_acct", "mo_sin_old_rev_tl_op", "funded_amount", "funded_amnt_inv", "sub_grade",
  "title",  "percent_bc_gt_75", "bc_open_to_buy", "revol_bal", "total_bc_limit", "total_acc", "num_sats", "num_rev_accts", "num_op_rev_tl", 
  "num_actv_bc_tl", "num_actv_rev_tl", "num_rev_tl_bal_gt_0", "num_il_tl", "num_bc_tl", "num_bc_sats", "mths_since_recent_bc", "mths_since_recent_inq", 
  "num_tl_op_past_12m", "acc_open_past_24mths", 
  "mo_sin_rcnt_tl", "mo_sin_rcnt_rev_tl_op", "funded_amnt", "total_il_high_credit_limit"

)

data <- data %>% select(-any_of(redundant_vars))

#Step 8: Remove apparent weak variables (contributing less to the overall model) 
weak_vars <- c("pub_rec", "pub_rec_bankruptcies", "tax_liens", "initial_list_status")
# Remove them from the dataset
data <- data[ , !(names(data) %in% weak_vars)]

#Summary of the remaining variables
summary(data)
str(data)

#Breaking
var_data <- data
str(var_data)

#Further cleaning
#Renaming variables
library(dplyr)
str(var_data)
var_data <- var_data %>%
  rename(
    Requested_Loan_Amount = loan_amnt,
    Loan_Term_Duration = term,
    Interest_Rate = int_rate,
    Monthly_Installment = installment,
    Credit_Grade = grade,
    Employment_Length = emp_length,
    Home_Ownership_Type = home_ownership,
    Annual_Income = annual_inc,
    Income_Verification_Status = verification_status,
    Loan_Issue_Date = issue_d,
    Loan_Status = loan_status,
    Loan_Purpose = purpose,
    Debt_to_Income_Ratio = dti,
    Delinquencies_in_2_Yrs = delinq_2yrs,
    First_Credit_Line = earliest_cr_line,
    FICO_Score_Low = fico_range_low,
    FICO_Score_High = fico_range_high,
    Credit_Inquiries_6M = inq_last_6mths,
    Open_Credit_Lines = open_acc,
    Revolving_Credit_Utilization = revol_util,
    Mortgage_Accounts = mort_acc,
    Accounts_Ever_120_Days_Past_Due = num_accts_ever_120_pd,
    Percent_Lines_Never_Delinquent = pct_tl_nvr_dlq,
    Total_Highest_Credit_Limit = tot_hi_cred_lim
  )

#Assign proper data types 
library(dplyr)
library(lubridate)

var_data <- var_data %>%
  mutate(
    Requested_Loan_Amount = as.numeric(Requested_Loan_Amount),
    Loan_Term_Duration = as.factor(Loan_Term_Duration),
    Interest_Rate = as.numeric(Interest_Rate),
    Monthly_Installment = as.numeric(Monthly_Installment),
    Credit_Grade = as.factor(Credit_Grade),
    Employment_Length = as.factor(Employment_Length),
    Home_Ownership_Type = as.factor(Home_Ownership_Type),
    Annual_Income = as.numeric(Annual_Income),
    Income_Verification_Status = as.factor(Income_Verification_Status),
    Loan_Issue_Date = my(Loan_Issue_Date),           # converts from "Dec-15" etc.
    First_Credit_Line = my(First_Credit_Line),       # same format as above
    Loan_Status = as.factor(Loan_Status),
    Loan_Purpose = as.factor(Loan_Purpose),
    Debt_to_Income_Ratio = as.numeric(Debt_to_Income_Ratio),
    Delinquencies_in_2_Yrs = as.integer(Delinquencies_in_2_Yrs),
    FICO_Score_Low = as.integer(FICO_Score_Low),
    FICO_Score_High = as.integer(FICO_Score_High),
    Credit_Inquiries_6M = as.integer(Credit_Inquiries_6M),
    Open_Credit_Lines = as.integer(Open_Credit_Lines),
    Revolving_Credit_Utilization = as.numeric(Revolving_Credit_Utilization),
    Mortgage_Accounts = as.integer(Mortgage_Accounts),
    Accounts_Ever_120_Days_Past_Due = as.integer(Accounts_Ever_120_Days_Past_Due),
    Percent_Lines_Never_Delinquent = as.numeric(Percent_Lines_Never_Delinquent),
    Total_Highest_Credit_Limit = as.numeric(Total_Highest_Credit_Limit),
    application_type = as.factor(application_type)
  )



#Finding average fico and removing high/low range
var_data <- var_data %>%
  mutate(
    Avg_FICO_Score = round((FICO_Score_Low + FICO_Score_High) / 2)
  ) %>%
  select(-FICO_Score_Low, -FICO_Score_High)


#Handling Dates: For usefulness
#Engineer credit tenure (in months) from First_Credit_Line and Loan_Issue_Date
var_data <- var_data %>%
  mutate(
    Credit_Tenure_Months = as.period(interval(First_Credit_Line, Loan_Issue_Date), unit = "months")$month +
      as.period(interval(First_Credit_Line, Loan_Issue_Date), unit = "years")$year * 12
  )



#Taking out loan issue month and year from loan issue date
var_data <- var_data %>%
  mutate(
    Loan_Issue_Year = factor(year(Loan_Issue_Date), ordered = TRUE),
    Loan_Issue_Month = month(Loan_Issue_Date, label = TRUE, abbr = TRUE),
  )

str(var_data)
summary(var_data)

#Sanity Check
summary(var_data)               # Look for unexpected NAs or outliers
# Check for NAs or empty strings in each column
sapply(var_data, function(x) sum(is.na(x) | x == ""))
# Count NAs column-wise
any(duplicated(var_data))      # Check for duplicate rows


# Drop rows with any NA values
var_data_clean <- var_data[complete.cases(var_data), ]

# Replace empty strings in Employment_Length with "Missing"
var_data_clean$Employment_Length <- as.character(var_data_clean$Employment_Length)
var_data_clean$Employment_Length[var_data_clean$Employment_Length == ""] <- "Missing"
var_data_clean$Employment_Length <- as.factor(var_data_clean$Employment_Length)


View(var_data)
summary(var_data_clean)





#Break
final_data <- var_data_clean
final_data1 <- final_data
str(final_data)
summary(final_data$Delinquencies_in_2_Yrs)


# Step 1: Select numeric columns
numeric_cols <- sapply(final_data1, is.numeric)
numeric_data <- final_data1[, numeric_cols]
# Step 2: Compute Z-scores
z_scores <- scale(numeric_data)
# Step 3: Identify outliers using |Z| > 3
outlier_matrix <- abs(z_scores) > 3
# Step 4: Count outliers per variable
outlier_counts <- colSums(outlier_matrix, na.rm = TRUE)
# View outlier counts
outlier_counts[outlier_counts > 0]
numeric_data <- final_data1[, sapply(final_data1, is.numeric)]
# Step 3: Calculate Z-scores
z_scores <- scale(numeric_data)
# Step 4: Identify outlier values (absolute Z-score > 3)
outlier_matrix <- abs(z_scores) > 3
# Step 5: Identify rows with any outlier
rows_to_remove <- apply(outlier_matrix, 1, any)
# Step 6: Create cleaned dataset by removing outlier rows
final_data2 <- final_data1[!rows_to_remove, ]
str(final_data2)
cat("Original rows:", nrow(final_data1), "\n")


#Removing Unused factor levels
# Step 1: Identify all factor columns
factor_cols <- sapply(final_data2, is.factor)

# Step 2: For each factor column, show levels with zero rows
for (colname in names(factor_cols)[factor_cols]) {
  tbl <- table(final_data2[[colname]])
  unused <- names(tbl[tbl == 0])
  if (length(unused) > 0) {
    cat("Column:", colname, "\n")
    cat("Unused Levels:", paste(unused, collapse = ", "), "\n\n")
  }
}

# Step 3: Drop unused levels for all factor columns
final_data2 <- droplevels(final_data2)




summary(final_data2)
nrow(final_data2)
summary(var_data_clean$Credit_Tenure_Months / 12)





summary(final_data2$Loan_Status)


#Break
#Break
#Visualizations and modelling next on final_data2


#Visualizations
library(ggplot2)
library(dplyr)

####a) Distribution of Loans by Loan Status
ggplot(final_data2, aes(x = Loan_Status, fill = Loan_Status)) +
  geom_bar() +
  labs(title = "Distribution of Loans by Loan Status", x = "Loan Status", y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


####b) Interest Rates Across Years

# Group and summarize
interest_summary <- final_data2 %>%
  group_by(Loan_Issue_Year) %>%
  summarise(
    Avg_Interest = mean(Interest_Rate, na.rm = TRUE),
    SD = sd(Interest_Rate, na.rm = TRUE),
    Count = n(),
    SE = SD / sqrt(Count),
    CI_Lower = Avg_Interest - 1.96 * SE,
    CI_Upper = Avg_Interest + 1.96 * SE
  )

# Line plot with confidence ribbon
ggplot(interest_summary, aes(x = Loan_Issue_Year, y = Avg_Interest)) +
  geom_line(color = "#0073C2", size = 1.2) +
  geom_point(color = "#0073C2", size = 2) +
  geom_ribbon(aes(ymin = CI_Lower, ymax = CI_Upper), alpha = 0.2, fill = "#0073C2") +
  labs(
    title = "Average Interest Rate by Year",
    x = "Loan Issue Year",
    y = "Average Interest Rate (%)"
  ) +
  theme_minimal()


#####c) Loan Status by Term Length

ggplot(final_data2, aes(x = Loan_Term_Duration, fill = Loan_Status)) +
  geom_bar(position = "fill") +
  labs(title = "Loan Status Proportion by Term Length", x = "Term", y = "Proportion") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()


######d) Loan Amount by Loan Status

ggplot(final_data2, aes(x = Loan_Status, y = Requested_Loan_Amount, fill = Loan_Status)) +
  geom_boxplot() +
  labs(title = "Loan Amount Distribution by Loan Status", x = "Loan Status", y = "Requested Loan Amount") +
  theme_minimal()

####e) DTI vs Open Credit Lines

final_data3 <- final_data2 %>%
  mutate(Open_Acc_Bin = cut(Open_Credit_Lines,
                            breaks = c(0, 2, 5, 10, 15, 20, 25, Inf),
                            labels = c("0-2", "3-5", "6-10", "11-15", "16-20", "21-25", "26+"),
                            include.lowest = TRUE))

# Create the boxplot
ggplot(final_data3, aes(x = Open_Acc_Bin, y = Debt_to_Income_Ratio)) +
  geom_boxplot(fill = "#1f78b4", color = "black", outlier.alpha = 0.3) +
  labs(
    title = "Debt-to-Income Ratio Across Open Credit Line Groups",
    x = "Open Credit Lines (Grouped)",
    y = "Debt-to-Income Ratio"
  ) +
  theme_minimal()


####f) Default Rate by Year and Month
#####i. By Year


library(dplyr)
default_year <- final_data2 %>%
  mutate(Default = ifelse(Loan_Status == "Charged Off", 1, 0)) %>%
  group_by(Loan_Issue_Year) %>%
  summarise(Default_Rate = mean(Default))

ggplot(default_year, aes(x = Loan_Issue_Year, y = Default_Rate)) +
  geom_line(group = 1, color = "red") +
  geom_point(size = 2) +
  labs(title = "Default Rate by Year", x = "Year", y = "Default Rate") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()

####ii. By Month


default_month <- final_data2 %>%
  mutate(Default = ifelse(Loan_Status == "Charged Off", 1, 0)) %>%
  group_by(Loan_Issue_Month) %>%
  summarise(Default_Rate = mean(Default))

ggplot(default_month, aes(x = Loan_Issue_Month, y = Default_Rate)) +
  geom_col(fill = "darkorange") +
  labs(title = "Default Rate by Month", x = "Month", y = "Default Rate") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()

#Correlation matrix
# Step 1: Select only numeric columns
numeric_vars <- final_data2[sapply(final_data2, is.numeric)]

# Step 2: Calculate correlation matrix
cor_matrix <- cor(numeric_vars, use = "complete.obs")

# Step 3: View the correlation matrix
print(round(cor_matrix, 2))

# Optional: Visualize using corrplot (if you want a heatmap)
install.packages("corrplot")  # Run only once
library(corrplot)

# Clear current graphics device
dev.off()    # Closes current plot device (ignore warning if none is open)
plot.new()   # Starts a new plot frame

# Plot again with smaller label size (tl.cex) to prevent overlap
corrplot(cor_matrix,
         method = "color",
         type = "upper",
         tl.col = "black",
         tl.cex = 0.6,         # Reduce label size
         number.cex = 0.5)     # Reduce correlation number size



str(var_data)
str(final_data2)


#Binary Logistic Regression 
# Install required packages (only once)
install.packages("smotefamily")
install.packages("fastDummies")
install.packages("caret")
install.packages("dplyr")

# Load libraries
library(smotefamily)
library(fastDummies)
library(caret)
library(dplyr)

# Step 1: Prepare the data
reg1 <- final_data2
reg1 <- reg1[reg1$Loan_Status %in% c("Fully Paid", "Charged Off", "Default"), ]
reg1$loan_default <- ifelse(reg1$Loan_Status == "Fully Paid", 0, 1)
reg1$loan_default <- as.factor(reg1$loan_default)

reg1 <- subset(reg1, select = -c(
  Loan_Status,
  Loan_Issue_Date,
  First_Credit_Line,
  application_type,
  Percent_Lines_Never_Delinquent,
  Revolving_Credit_Utilization,
  Credit_Grade,
  Loan_Issue_Year,
  Requested_Loan_Amount
))
reg1 <- reg1[complete.cases(reg1), ]

# Step 2: Train-test split (with seed)
set.seed(123)
train_index <- sample(1:nrow(reg1), size = 0.7 * nrow(reg1))
train_data <- reg1[train_index, ]
test_data  <- reg1[-train_index, ]

# Step 3: SMOTE + undersampling (with seed)
set.seed(123)
train_data$loan_default <- as.numeric(as.character(train_data$loan_default))
X <- train_data %>% select(-loan_default)
Y <- train_data$loan_default

# Create dummy variables
X <- fastDummies::dummy_cols(X, remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# SMOTE: oversample minority class (9763 → ~20,000)
dup_size <- round((20000 - sum(Y == 1)) / sum(Y == 1))
smote_result <- SMOTE(X, Y, K = 5, dup_size = dup_size)

train_data_bal <- smote_result$data
train_data_bal$loan_default <- as.factor(train_data_bal$class)
train_data_bal$class <- NULL

# Manual undersampling to match minority class size
minority_n <- sum(train_data_bal$loan_default == 1)
majority_df <- train_data_bal[train_data_bal$loan_default == 0, ]
minority_df <- train_data_bal[train_data_bal$loan_default == 1, ]

set.seed(123)
majority_df_under <- majority_df[sample(nrow(majority_df), minority_n), ]
train_data_bal <- rbind(majority_df_under, minority_df)

# Step 4: Train logistic regression
set.seed(123)
logit_model <- glm(loan_default ~ ., data = train_data_bal, family = "binomial")

# Step 5: Prepare test data (match dummy structure)
test_data_processed <- fastDummies::dummy_cols(test_data, remove_first_dummy = TRUE, remove_selected_columns = TRUE)
missing_cols <- setdiff(names(train_data_bal)[-ncol(train_data_bal)], names(test_data_processed))
for (col in missing_cols) {
  test_data_processed[[col]] <- 0
}
test_data_processed <- test_data_processed[, names(train_data_bal)[-ncol(train_data_bal)]]

# Step 6: Predict and evaluate
test_prob <- predict(logit_model, newdata = test_data_processed, type = "response")
test_pred <- ifelse(test_prob > 0.5, 1, 0)

test_pred_factor <- factor(test_pred, levels = c(0, 1), labels = c("Paid", "Default"))
actual_factor    <- factor(test_data$loan_default, levels = c(0, 1), labels = c("Paid", "Default"))

confusionMatrix(test_pred_factor, actual_factor, positive = "Default")
summary(logit_model)





#KNN
# Install required packages (run once)
install.packages("smotefamily")
install.packages("fastDummies")
install.packages("caret")
install.packages("dplyr")

# Load libraries
library(smotefamily)
library(fastDummies)
library(caret)
library(dplyr)

# Step 1: Set base dataset
kn <- final_data2

# Step 2: Filter and create binary target
kn <- kn[kn$Loan_Status %in% c("Fully Paid", "Charged Off", "Default"), ]
kn$loan_default <- ifelse(kn$Loan_Status == "Fully Paid", 0, 1)
kn$loan_default <- as.factor(kn$loan_default)

# Step 3: Drop irrelevant columns
kn <- subset(kn, select = -c(
  Loan_Status,
  Loan_Issue_Date,
  First_Credit_Line,
  application_type,
  Percent_Lines_Never_Delinquent,
  Revolving_Credit_Utilization,
  Credit_Grade,
  Loan_Issue_Year,
  Requested_Loan_Amount
))

# Remove missing values
kn <- kn[complete.cases(kn), ]

# Step 4: Train-test split
set.seed(123)
train_index <- sample(1:nrow(kn), size = 0.7 * nrow(kn))
train_data <- kn[train_index, ]
test_data  <- kn[-train_index, ]

# Step 5: SMOTE + manual undersampling
set.seed(123)
train_data$loan_default <- as.numeric(as.character(train_data$loan_default))
X <- train_data %>% select(-loan_default)
Y <- train_data$loan_default

# Dummy encoding
X <- fastDummies::dummy_cols(X, remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# Apply SMOTE
dup_size <- round((20000 - sum(Y == 1)) / sum(Y == 1))
smote_result <- SMOTE(X, Y, K = 5, dup_size = dup_size)

train_data_bal <- smote_result$data
train_data_bal$loan_default <- as.factor(train_data_bal$class)
train_data_bal$class <- NULL

# Manual undersampling
minority_n <- sum(train_data_bal$loan_default == 1)
majority_df <- train_data_bal[train_data_bal$loan_default == 0, ]
minority_df <- train_data_bal[train_data_bal$loan_default == 1, ]
set.seed(123)
majority_df_under <- majority_df[sample(nrow(majority_df), minority_n), ]
train_data_bal <- rbind(majority_df_under, minority_df)

# Step 6: Remove zero variance predictors
zero_var_info <- nearZeroVar(train_data_bal[, -ncol(train_data_bal)], saveMetrics = TRUE)
non_zero_cols <- rownames(zero_var_info[!zero_var_info$zeroVar, ])
train_data_bal <- train_data_bal[, c(non_zero_cols, "loan_default")]

# Step 7: Scale features
pre_proc <- preProcess(train_data_bal[, -ncol(train_data_bal)], method = c("center", "scale"))
train_scaled <- predict(pre_proc, train_data_bal[, -ncol(train_data_bal)])
train_scaled$loan_default <- train_data_bal$loan_default

# Step 8: Cross-validation to tune k
set.seed(123)
train_control <- trainControl(method = "cv", number = 5)
knn_tuned <- train(
  loan_default ~ .,
  data = train_scaled,
  method = "knn",
  trControl = train_control,
  tuneGrid = expand.grid(k = seq(3, 15, 2))
)

# Print best k
print(knn_tuned$bestTune)

# Step 9: Prepare and scale test data
test_data_processed <- fastDummies::dummy_cols(test_data, remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# Align test data columns with training data
missing_cols <- setdiff(names(train_scaled)[-ncol(train_scaled)], names(test_data_processed))
for (col in missing_cols) {
  test_data_processed[[col]] <- 0
}
test_data_processed <- test_data_processed[, names(train_scaled)[-ncol(train_scaled)]]

# Apply same scaling as training
test_scaled <- predict(pre_proc, test_data_processed)

# Step 10: Predict and evaluate
knn_pred <- predict(knn_tuned, newdata = test_scaled)

knn_pred_factor <- factor(knn_pred, levels = c(0, 1), labels = c("Paid", "Default"))
actual_factor   <- factor(test_data$loan_default, levels = c(0, 1), labels = c("Paid", "Default"))

confusionMatrix(knn_pred_factor, actual_factor, positive = "Default")







#Decision Tree
# Install required packages (run once)
install.packages("rpart")
install.packages("caret")
install.packages("rpart.plot")
install.packages("smotefamily")
install.packages("fastDummies")
install.packages("dplyr")

# Load libraries
library(rpart)
library(caret)
library(rpart.plot)
library(smotefamily)
library(fastDummies)
library(dplyr)

# Step 1: Set base dataset
dt <- final_data2

# Step 2: Filter and create binary target
dt <- dt[dt$Loan_Status %in% c("Fully Paid", "Charged Off", "Default"), ]
dt$loan_default <- ifelse(dt$Loan_Status == "Fully Paid", 0, 1)
dt$loan_default <- as.factor(dt$loan_default)

# Step 3: Drop irrelevant columns
dt <- subset(dt, select = -c(
  Loan_Status,
  Loan_Issue_Date,
  First_Credit_Line,
  application_type,
  Percent_Lines_Never_Delinquent,
  Revolving_Credit_Utilization,
  Credit_Grade,
  Loan_Issue_Year,
  Requested_Loan_Amount
))
dt <- dt[complete.cases(dt), ]

# Step 4: Train-test split
set.seed(123)
train_index <- sample(1:nrow(dt), size = 0.7 * nrow(dt))
train_data <- dt[train_index, ]
test_data  <- dt[-train_index, ]

# Step 5: SMOTE + undersampling
set.seed(123)
train_data$loan_default <- as.numeric(as.character(train_data$loan_default))
X <- train_data %>% select(-loan_default)
Y <- train_data$loan_default

X <- fastDummies::dummy_cols(X, remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# Apply SMOTE
dup_size <- round((20000 - sum(Y == 1)) / sum(Y == 1))
smote_result <- SMOTE(X, Y, K = 5, dup_size = dup_size)

train_data_bal <- smote_result$data
train_data_bal$loan_default <- as.factor(smote_result$data$class)
train_data_bal$class <- NULL

# Undersample majority class
minority_n <- sum(train_data_bal$loan_default == 1)
majority_df <- train_data_bal[train_data_bal$loan_default == 0, ]
minority_df <- train_data_bal[train_data_bal$loan_default == 1, ]

set.seed(123)
majority_df_under <- majority_df[sample(nrow(majority_df), minority_n), ]
train_data_bal <- rbind(majority_df_under, minority_df)

# Step 6: Train decision tree (full)
tree_model <- rpart(loan_default ~ ., data = train_data_bal, method = "class", cp = 0.0001)

# Step 7: Prune the tree (manual cp)
pruned_tree <- prune(tree_model, cp = 0.00075)

# Visualize pruned tree
rpart.plot(pruned_tree, extra = 106, type = 4, main = "Pruned Decision Tree (cp = 0.00075)")

# Step 8: Prepare test data (dummy matching)
test_data_processed <- fastDummies::dummy_cols(test_data, remove_first_dummy = TRUE, remove_selected_columns = TRUE)
missing_cols <- setdiff(names(train_data_bal)[-ncol(train_data_bal)], names(test_data_processed))
for (col in missing_cols) {
  test_data_processed[[col]] <- 0
}
test_data_processed <- test_data_processed[, names(train_data_bal)[-ncol(train_data_bal)]]

# Step 9: Predict using pruned tree (threshold = 0.5)
tree_probs <- predict(pruned_tree, newdata = test_data_processed, type = "prob")
tree_pred <- factor(ifelse(tree_probs[, "1"] > 0.5, 1, 0), levels = c(0, 1), labels = c("Paid", "Default"))
actual     <- factor(test_data$loan_default, levels = c(0, 1), labels = c("Paid", "Default"))

cat("\n--- Confusion Matrix: Pruned Decision Tree (Threshold = 0.5) ---\n")
print(confusionMatrix(tree_pred, actual, positive = "Default"))





