
cancer_df <- read.csv("CancerdataOS(TCGA-CDR).csv", sep = ",")
head(cancer_df)
str(cancer_df)

cat("Number of Rows before preprocess: ",nrow(cancer_df))
cat("Number of Columns before preprocess: ",ncol(cancer_df))

#starting data preproccessing 
cancer_df <- cancer_df[is.na(cancer_df$Redaction) | cancer_df$Redaction != "Redacted", ]
cancer_df <- cancer_df[!is.na(cancer_df$OS), ]

cat("Number of Rows after preprocess: ",nrow(cancer_df))
cat("Number of Columns after preprocess: ",ncol(cancer_df))

missing_tokens <- c("[Not Available]", "[Not Applicable]", "[Discrepancy]",
                    "[Unknown]", "[Not Evaluated]", "NA", "")
for (col in names(df)) {
  if (is.character(df[[col]])) {
    df[[col]][df[[col]] %in% missing_tokens] <- NA
  }
}  