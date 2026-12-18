## Description: Predict the 5-year risk of CVD with the four country models
## and their ensemble (the mean of the four risks). Run from this folder.
##
## Author: Adrian G. Zucco
## ------------------------------------

library(lightgbm)

# One row per individual, sex coded 0 = male, 1 = female
data <- read.csv("example_data.csv")
stopifnot(all(data$sex %in% c(0, 1)))

model_files <- list.files("../final_models", pattern = "_gbt_commonFeat_trainedModel\\.txt$", full.names = TRUE)

risks <- sapply(model_files, function(path) {
  # Feature names, in the order the model expects
  header <- readLines(path, n = 50)
  features <- strsplit(sub("^feature_names=", "", grep("^feature_names=", header, value = TRUE)), " ")[[1]]
  missing <- setdiff(features, names(data))
  if (length(missing) > 0) stop(basename(path), " needs the columns: ", paste(missing, collapse = ", "))
  predict(lgb.load(path), as.matrix(data[, features]))
})
colnames(risks) <- paste0("risk_", sub("_.*", "", basename(model_files)))

predictions <- data.frame(id = data$id, risks, risk_ensemble = rowMeans(risks))
write.csv(predictions, "predictions.csv", row.names = FALSE)

# Mean predicted risk by sex
aggregate(predictions[-1], by = list(sex = ifelse(data$sex == 0, "male", "female")), FUN = mean)
