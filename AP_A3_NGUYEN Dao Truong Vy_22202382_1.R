# ============================
# 1 – DATA CLEANING & EDA
# ============================

# ----------------------------
# 1. Automatically install and load packages
# ----------------------------
packages <- c("tidyverse", "ggplot2", "readr")

install_if_missing <- function(pkg){
  if(!require(pkg, character.only = TRUE)){
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

lapply(packages, install_if_missing)

# ----------------------------
# 2. Read data
# ----------------------------
eng  <- read_csv("C:/Users/Admin/Downloads/Engine.csv", na = c("?", "NA", ""))
auto <- read_csv("C:/Users/Admin/Downloads/Automobile.csv", na = c("?", "NA", ""))
maint <- read_csv("C:/Users/Admin/Downloads/Maintenance.csv", na = c("?", "NA", ""))

# ----------------------------
# 3. Replace "?" with NA (processed on read)
# ----------------------------
# Check the NA count after reading
na_eng_before  <- sum(is.na(eng))
na_auto_before <- sum(is.na(auto))
na_maint_before <- sum(is.na(maint))

cat("Initial NA number - Engine:", na_eng_before, "\n")
cat("Initial NA number - Automobile:", na_auto_before, "\n")
cat("Initial NA number - Maintenance:", na_maint_before, "\n")

# ----------------------------
# 4. Convert BodyStyles, FuelTypes, ErrorCodes into factor
# ----------------------------
auto$BodyStyles <- as.factor(auto$BodyStyles)
eng$FuelType <- as.factor(eng$FuelTypes)

if("ErrorCodes" %in% colnames(maint)){
  maint$ErrorCodes <- as.factor(maint$ErrorCodes)
}

# ----------------------------
# 5. Replace NA in Horsepower with median
# ----------------------------
median_hp <- median(eng$Horsepower, na.rm = TRUE)
eng$Horsepower[is.na(eng$Horsepower)] <- median_hp

cat("Median horsepower dùng để thay thế:", median_hp, "\n")

# ----------------------------
# 6. Check the number of affected lines
# ----------------------------
affected_hp_rows <- sum(is.na(eng$Horsepower))
cat("Number of Horsepower lines remaining NA after processing:", affected_hp_rows, "\n")

# ----------------------------
# 7. Draw a Horsepower Distribution Graph
# ----------------------------
ggplot(eng, aes(x = Horsepower)) +
  geom_histogram(binwidth = 15, fill = "steelblue", color = "black") +
  theme_minimal() +
  labs(
    title = "Horsepower Distribution",
    x = "Horsepower",
    y = "Count"
  )
