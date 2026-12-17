cancer_df <- read.csv("CancerdataOS(TCGA-CDR).csv",
                      stringsAsFactors = FALSE,
                      na.strings = missing_tokens)


cancer_df <- cancer_df[is.na(cancer_df$Redaction) | cancer_df$Redaction != "Redacted", ]
cancer_df <- cancer_df[!is.na(cancer_df$OS), ]

s <- cancer_df$ajcc_pathologic_tumor_stage
s[is.na(s)] <- cancer_df$clinical_stage[is.na(s)]
s <- trimws(s)

stage_clean <- rep("Other", length(s))
stage_clean[is.na(s)] <- "Missing"
stage_clean[s %in% c("Stage IV", "Stage IVA", "Stage IVB", "Stage IVC", "IVa", "IVb")] <- "Stage_IV"
stage_clean[s %in% c("Stage III", "Stage IIIA", "Stage IIIB", "Stage IIIC", "Stage IIIC1", "Stage IIIC2", "III")] <- "Stage_III"
stage_clean[s %in% c("Stage II", "Stage IIA", "Stage IIA1", "Stage IIA2", "Stage IIB", "Stage IIC", "IIa", "IIb")] <- "Stage_II"
stage_clean[s %in% c("Stage I", "Stage IA", "Stage IA1", "Stage IA2", "Stage IB", "Stage IB1", "Stage IB2", "Stage IC", "Stage 0", "IS", "Stage IS", "I")] <- "Stage_I_0_IS"
cancer_df$stage_unified <- stage_clean


keep_cols <- c("OS", "type", "age_at_initial_pathologic_diagnosis",
               "gender", "race", "stage_unified", "histological_grade")
cancer_df <- cancer_df[, keep_cols]

cancer_df$OS <- factor(ifelse(cancer_df$OS == 1, "Deceased", "Alive"),
                       levels = c("Alive", "Deceased"))

print(table(cancer_df$OS))
print(table(cancer_df$stage_unified))
print(colSums(is.na(cancer_df)))


set.seed(42)
alive_idx    <- which(cancer_df$OS == "Alive")
deceased_idx <- which(cancer_df$OS == "Deceased")

train_idx <- c(
  sample(alive_idx,    size = round(0.80 * length(alive_idx))),
  sample(deceased_idx, size = round(0.80 * length(deceased_idx)))
)

train_df <- cancer_df[train_idx, ]
test_df  <- cancer_df[-train_idx, ]

train_df$age_at_initial_pathologic_diagnosis <- as.numeric(train_df$age_at_initial_pathologic_diagnosis)
test_df$age_at_initial_pathologic_diagnosis  <- as.numeric(test_df$age_at_initial_pathologic_diagnosis)

age_median <- median(train_df$age_at_initial_pathologic_diagnosis, na.rm = TRUE)
train_df$age_at_initial_pathologic_diagnosis[is.na(train_df$age_at_initial_pathologic_diagnosis)] <- age_median
test_df$age_at_initial_pathologic_diagnosis[is.na(test_df$age_at_initial_pathologic_diagnosis)]   <- age_median

age_mean <- mean(train_df$age_at_initial_pathologic_diagnosis)
age_sd   <- sd(train_df$age_at_initial_pathologic_diagnosis)

train_df$age_at_initial_pathologic_diagnosis <- (train_df$age_at_initial_pathologic_diagnosis - age_mean) / age_sd
test_df$age_at_initial_pathologic_diagnosis  <- (test_df$age_at_initial_pathologic_diagnosis - age_mean) / age_sd

cat_cols <- c("type", "gender", "race", "stage_unified", "histological_grade")
for (col in cat_cols) {
  train_df[[col]][is.na(train_df[[col]])] <- "Missing"
  test_df[[col]][is.na(test_df[[col]])]   <- "Missing"
  
  lvls <- union(unique(train_df[[col]]), unique(test_df[[col]]))
  train_df[[col]] <- factor(train_df[[col]], levels = lvls)
  test_df[[col]]  <- factor(test_df[[col]], levels = lvls)
}

cat("Train rows:", nrow(train_df), "| Test rows:", nrow(test_df), "\n")
cat("Total NAs in train:", sum(is.na(train_df)), "| Total NAs in test:", sum(is.na(test_df)), "\n")
print(prop.table(table(train_df$OS)))
print(prop.table(table(test_df$OS)))


library(nnet)
library(e1071)
library(neuralnet)
library(naivebayes)

#logistic regression
log_model <- glm(OS ~ ., data = train_df, family = binomial)
log_prob  <- predict(log_model, newdata = test_df, type = "response")
log_pred  <- factor(ifelse(log_prob >= 0.5, "Deceased", "Alive"),
                    levels = c("Alive", "Deceased"))

log_cm <- table(Predicted = log_pred, Actual = test_df$OS)
print(log_cm)

log_acc  <- mean(log_pred == test_df$OS)
log_prec <- log_cm["Deceased", "Deceased"] / sum(log_cm["Deceased", ])
log_rec  <- log_cm["Deceased", "Deceased"] / sum(log_cm[, "Deceased"])
log_f1   <- 2 * log_prec * log_rec / (log_prec + log_rec)


#Naive bayes
nb_model <- naive_bayes(OS ~ ., data = train_df, laplace = 1)
nb_pred  <- predict(nb_model, newdata = test_df)

nb_cm <- table(Predicted = nb_pred, Actual = test_df$OS)
print(nb_cm)

nb_acc  <- mean(nb_pred == test_df$OS)
nb_prec <- nb_cm["Deceased", "Deceased"] / sum(nb_cm["Deceased", ])
nb_rec  <- nb_cm["Deceased", "Deceased"] / sum(nb_cm[, "Deceased"])
nb_f1   <- 2 * nb_prec * nb_rec / (nb_prec + nb_rec)
print(nb_acc)



#ANN
set.seed(42)
ann_model <- nnet(OS ~ ., data = train_df, size = 5, decay = 0.01, maxit = 300, trace = FALSE)
ann_pred  <- factor(predict(ann_model, newdata = test_df, type = "class"),
                    levels = c("Alive", "Deceased"))

ann_cm <- table(Predicted = ann_pred, Actual = test_df$OS)
print(ann_cm)

ann_acc  <- mean(ann_pred == test_df$OS)
ann_prec <- ann_cm["Deceased", "Deceased"] / sum(ann_cm["Deceased", ])
ann_rec  <- ann_cm["Deceased", "Deceased"] / sum(ann_cm[, "Deceased"])
ann_f1   <- 2 * ann_prec * ann_rec / (ann_prec + ann_rec)
print(ann_acc)


results <- data.frame(
  Model     = c("Logistic Regression", "Naive Bayes", "ANN"),
  Accuracy  = round(c(log_acc, nb_acc, ann_acc) * 100, 2),
  Precision = round(c(log_prec, nb_prec, ann_prec), 4),
  Recall    = round(c(log_rec, nb_rec, ann_rec), 4),
  F1_Score  = round(c(log_f1, nb_f1, ann_f1), 4)
)

print(results)
