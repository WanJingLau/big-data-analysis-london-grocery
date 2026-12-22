# Lau Wan Jing, 5011CEM Big Data Programming Project

# Compare sequential and parallel CSV imports
library(parallel)
library(microbenchmark)
library(ggplot2)
library(dplyr)
library(readr)
library(janitor)

# Rscript supplies the script path. When sourcing in VS Code, open the project root.
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
project_dir <- if (length(script_arg)) {
  dirname(normalizePath(sub("^--file=", "", script_arg[[1]])))
} else {
  getwd()
}
data_dir <- file.path(project_dir, "DATASET")
output_dir <- file.path(project_dir, "outputs")
if (!dir.exists(data_dir)) stop("Cannot find the project DATASET folder: ", data_dir)
dir.create(output_dir, showWarnings = FALSE)
csv_files <- list.files(data_dir, pattern = "[.]csv$", full.names = TRUE)
if (!length(csv_files)) stop("No CSV inputs found in ", data_dir)

benchmark_import <- function(files) {
  cores <- detectCores()
  workers <- if (is.na(cores)) 1L else min(4L, cores, length(files))
  cluster <- makeCluster(workers)
  on.exit(stopCluster(cluster))
  microbenchmark(
    sequential = lapply(files, read.csv),
    parallel = parLapply(cluster, files, read.csv),
    times = 3L, unit = "ms"
  )
}
compare <- benchmark_import(csv_files)
print(compare)

# Batch runs collect the plots in a single PDF.
if (!interactive()) pdf(file.path(output_dir, "analysis-plots.pdf"))
print(ggplot(as.data.frame(compare), aes(x = expr, y = time / 1e6)) +
        geom_point() + labs(x = "CSV import method", y = "Elapsed time (ms)"))

# Combine the December datasets and select the three analysis variables.
files <- file.path(data_dir, c("Dec_borough_grocery.csv", "Dec_msoa_grocery.csv",
                               "Dec_osward_grocery.csv"))
df <- bind_rows(lapply(files, read_csv, show_col_types = FALSE))
data <- select(df, energy_density, avg_age, num_transactions)
data <- remove_empty(data, which = "rows")
data <- remove_empty(data, which = "cols")
colnames(data) <- c("Product_calories", "Average_age", "Number_of_transactions")
str(data)
write.csv(data, file.path(output_dir, "FinalDataset.csv"), row.names = FALSE)
write.csv(df, file.path(output_dir, "FinalCombiningDataset.csv"), row.names = FALSE)

# Descriptive Analysis

# minimum, maximum of product calories
min(data$Product_calories)
max(data$Product_calories)

# minimum, maximum of average age
min(data$Average_age)
max(data$Average_age)

# minimum, maximum of number of transactions
min(data$Number_of_transactions)
max(data$Number_of_transactions)

# mean of product calories, average age and number of transactions
mean(data$Product_calories)
mean(data$Average_age)
mean(data$Number_of_transactions)

# median of product calories, average age and number of transactions
median(data$Product_calories)
median(data$Average_age)
median(data$Number_of_transactions)

# first and third quartile of product calories, average age and number of transactions
quantile(data$Product_calories, 0.25)
quantile(data$Product_calories, 0.75)

quantile(data$Average_age, 0.25)
quantile(data$Average_age, 0.75)

quantile(data$Number_of_transactions, 0.25)
quantile(data$Number_of_transactions, 0.75)

# interquartile range of product calories, average age and number of transactions
IQR(data$Product_calories)
IQR(data$Average_age)
IQR(data$Number_of_transactions)

# standard deviation, variance and range
sd(data$Product_calories)
sd(data$Average_age)
sd(data$Number_of_transactions)

var(data$Product_calories)
var(data$Average_age)
var(data$Number_of_transactions)

range(data$Product_calories)
range(data$Average_age)
range(data$Number_of_transactions)

# standard deviation and variance of three columns
lapply(data[, 1:3], sd)
lapply(data[, 1:3], var)

# Summarize the descriptive analysis of the data
summary(data)

# More descriptive analysis
library(pastecs)
stat.desc(data)

# coefficient of variation
sd(data$Product_calories) / mean(data$Product_calories)
sd(data$Average_age) / mean(data$Average_age)
sd(data$Number_of_transactions) / mean(data$Number_of_transactions)

################################################################################

# Data Analysis

# Correlation Test

# For visualize data
library("ggpubr")

# check whether the highest calories have a relationship with the consumer age (average age will affect product calories that consumer intake or not)
print(ggscatter(data, x = "Average_age", y = "Product_calories",
          add = "reg.line", conf.int = TRUE,
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Average age", ylab = "Product calories(kcal)"))

# Correlation test information, using pearson method
res <- cor.test(data$Product_calories, data$Average_age, 
         method = "pearson")
res
res$p.value # p value
res$estimate # corr value


# check whether the highest transaction have a relationship with the product calories (number of transaction will affect the product calories that consumer intake or not)
print(ggscatter(data, x = "Number_of_transactions", y = "Product_calories",
          add = "reg.line", conf.int = TRUE, 
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Number of transactions", ylab = "Product calories(kcal)"))

# Correlation test information, using pearson method
res <- cor.test(data$Product_calories, data$Number_of_transactions, 
         method = "pearson")
res
res$p.value # p value
res$estimate # corr value

# Each area

# Correlation in Borough Area

# Read data file
boroughAreaDec <- read.csv(file.path(data_dir, "Dec_borough_grocery.csv"))
# View resulting data frame
head(boroughAreaDec[, c("energy_density", "avg_age", "num_transactions")])
# Keep the targeted columns: product calories, average age and number of transactions
boroughData = subset(boroughAreaDec, select = c(energy_density, avg_age, num_transactions))
head(boroughData)

# Change the columns name
colnames(boroughData) <- c("Product_calories", "Average_age","Number_of_transactions")

# product calories and average age
print(ggscatter(boroughData, x = "Average_age", y = "Product_calories",
          add = "reg.line", conf.int = TRUE,
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Average age", ylab = "Product calories(kcal)"))

res <- cor.test(boroughData$Product_calories, boroughData$Average_age,
                method = "pearson")
res
res$p.value
res$estimate

# product calories and number of transactions
print(ggscatter(boroughData, x = "Number_of_transactions", y = "Product_calories",
          add = "reg.line", conf.int = TRUE, 
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Number of transactions", ylab = "Product calories(kcal)"))

res <- cor.test(boroughData$Product_calories, boroughData$Number_of_transactions, 
                method = "pearson")
res
res$p.value
res$estimate


# Correlation in MSOA Area
msoaAreaDec <- read.csv(file.path(data_dir, "Dec_msoa_grocery.csv"))
# View resulting data frame
head(msoaAreaDec[, c("energy_density", "avg_age", "num_transactions")])
# Keep the targeted columns: product calories, average age and number of transactions
msoaData = subset(msoaAreaDec, select = c(energy_density, avg_age, num_transactions))
head(msoaData)
# Change the columns name
colnames(msoaData) <- c("Product_calories", "Average_age","Number_of_transactions")

# product calories and average age
print(ggscatter(msoaData, x = "Average_age", y = "Product_calories",
          add = "reg.line", conf.int = TRUE,
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Average age", ylab = "Product calories(kcal)"))

res <- cor.test(msoaData$Average_age, msoaData$Product_calories, 
                method = "pearson")
res
res$p.value
res$estimate

# product calories and number of transactions
print(ggscatter(msoaData, x = "Number_of_transactions", y = "Product_calories",
          add = "reg.line", conf.int = TRUE, 
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Number of transactions", ylab = "Product calories(kcal)"))

res <- cor.test(msoaData$Product_calories, msoaData$Number_of_transactions, 
                method = "pearson")
res
res$p.value
res$estimate


# Correlation in Osward Area
oswardAreaDec <- read.csv(file.path(data_dir, "Dec_osward_grocery.csv"))
# View resulting data frame
head(oswardAreaDec[, c("energy_density", "avg_age", "num_transactions")])
# Keep the targeted columns: product calories, average age and number of transactions
oswardData = subset(oswardAreaDec, select = c(energy_density, avg_age, num_transactions))
head(oswardData)
# Change the columns name
colnames(oswardData) <- c("Product_calories", "Average_age","Number_of_transactions")

# product calories and average age
print(ggscatter(oswardData, x = "Average_age", y = "Product_calories",
          add = "reg.line", conf.int = TRUE,
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Average age", ylab = "Product calories(kcal)"))

res <- cor.test(oswardData$Product_calories, oswardData$Average_age, 
                method = "pearson")
res
res$p.value
res$estimate

# product calories and number of transactions
print(ggscatter(oswardData, x = "Number_of_transactions", y = "Product_calories",
          add = "reg.line", conf.int = TRUE, 
          cor.coef = TRUE, cor.method = "pearson",
          xlab = "Number of transactions", ylab = "Product calories(kcal)"))

res <- cor.test(oswardData$Product_calories, oswardData$Number_of_transactions, 
                method = "pearson")
res
res$p.value
res$estimate

##############################################################

# Hypothesis testing

# Combines of three areas: Borough, MSOA and Osward
# fit linear model: Product calories and Average age
linear_model <- lm(Product_calories ~ Average_age, data=data)
# view summary of linear model
summary(linear_model)
plot(linear_model)

# fit linear model: Product calories and Number of transaction
linear_model <- lm(Product_calories ~ Number_of_transactions, data=data)
# view summary of linear model
summary(linear_model)
plot(linear_model)


# Borough Area

# fit linear model: Product calories and Average age
linear_model <- lm(Product_calories ~ Average_age, data=boroughData)
# view summary of linear model
summary(linear_model)
plot(linear_model)


# fit linear model: Product calories and Number of transaction
linear_model <- lm(Product_calories ~ Number_of_transactions, data=boroughData)
# view summary of linear model
summary(linear_model)
plot(linear_model)


# MSOA Area

# fit linear model: Product calories and Average age
linear_model <- lm(Product_calories ~ Average_age, data=msoaData)
# view summary of linear model
summary(linear_model)
plot(linear_model)

# fit linear model: Product calories and Number of transaction
linear_model <- lm(Product_calories ~ Number_of_transactions, data=msoaData)
# view summary of linear model
summary(linear_model)
plot(linear_model)


# Osward Area
# fit linear model: Product calories and Average age
linear_model <- lm(Product_calories ~ Average_age, data=oswardData)
# view summary of linear model
summary(linear_model)
plot(linear_model)


# fit linear model: Product calories and Number of transaction
linear_model <- lm(Product_calories ~ Number_of_transactions, data=oswardData)
# view summary of linear model
summary(linear_model)
plot(linear_model)

if (!interactive()) invisible(dev.off())
