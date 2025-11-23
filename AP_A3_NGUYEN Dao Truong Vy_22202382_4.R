library(dplyr)
library(ggplot2)
library(nnet)
library(broom)

# =====================================================
# 4.1 ERROR CODE FREQUENCY
# =====================================================
error_counts <- maint %>%
  dplyr::filter(!is.na(ErrorCodes)) %>%
  dplyr::count(ErrorCodes, sort = TRUE)

print(error_counts)

p_err <- ggplot(error_counts, aes(x = reorder(ErrorCodes, -n), y = n)) +
  geom_col() +
  labs(title = "ErrorCodes frequency", x = "ErrorCodes", y = "Count") +
  theme_minimal()

print(p_err)
ggsave("errorcodes_frequency.png", p_err, width = 6, height = 4)


# =====================================================
# 4.2 FACTORS AFFECTING MAINTENANCE METHOD
# =====================================================

# Make engine table unique (avoid many-to-many)
eng_unique <- eng %>%
  dplyr::distinct(EngineModel, .keep_all = TRUE)

# Build trouble dataset
trouble_full <- maint %>%
  dplyr::filter(!is.na(ErrorCodes) & ErrorCodes != "NoError") %>%
  dplyr::left_join(
    auto %>% dplyr::select(PlateNumber, BodyStyles, DriveWheels, EngineModel),
    by = "PlateNumber"
  ) %>%
  dplyr::left_join(
    eng_unique %>% dplyr::select(EngineModel, FuelType, EngineType),
    by = "EngineModel"
  )

# Clean METHODS factor
trouble_full <- trouble_full %>%
  dplyr::filter(!is.na(Methods), Methods != "NA")

trouble_full$Methods <- factor(
  trouble_full$Methods,
  levels = c("Urgent care", "Adjustment", "Replacement")
)

# =====================================================
# MULTINOM MODEL or CHI-SQUARE
# =====================================================
if (nrow(trouble_full) > 50) {
  
  trouble_full$BodyStyles <- factor(trouble_full$BodyStyles)
  trouble_full$ErrorCodes <- factor(trouble_full$ErrorCodes)
  
  m_multinom <- multinom(
    Methods ~ BodyStyles + ErrorCodes + FuelType + EngineType,
    data = trouble_full,
    trace = FALSE
  )
  
  summary_m <- summary(m_multinom)
  print(summary_m)
  
  # p-values (Wald test)
  zvals <- summary_m$coefficients / summary_m$standard.errors
  pvals <- (1 - pnorm(abs(zvals))) * 2
  print(pvals)
  
  print(broom::tidy(m_multinom))
  
} else {
  message("Not enough trouble cases; fallback to chi-square tests.")
  
  print(table(trouble_full$Methods, trouble_full$BodyStyles))
  print(table(trouble_full$Methods, trouble_full$ErrorCodes))
  
  if (nlevels(factor(trouble_full$BodyStyles)) > 1)
    print(chisq.test(table(trouble_full$Methods, trouble_full$BodyStyles)))
  
  if (nlevels(factor(trouble_full$ErrorCodes)) > 1)
    print(chisq.test(table(trouble_full$Methods, trouble_full$ErrorCodes)))
}


# =====================================================
# 4.3 VISUALIZATION
# =====================================================

# Methods by BodyStyles
p_meth_body <- trouble_full %>%
  dplyr::filter(!is.na(BodyStyles)) %>%
  dplyr::group_by(BodyStyles, Methods) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(BodyStyles) %>%
  dplyr::mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = BodyStyles, y = prop, fill = Methods)) +
  geom_col(position = "stack") +
  labs(
    title = "Proportion of Maintenance Methods by BodyStyles",
    y = "Proportion", x = "BodyStyles"
  ) +
  theme_minimal()

print(p_meth_body)
ggsave("methods_by_bodystyles.png", p_meth_body, width = 10, height = 5)


# Methods by ErrorCodes
p_meth_err <- trouble_full %>%
  dplyr::group_by(ErrorCodes, Methods) %>%
  dplyr::summarise(n = n(), .groups = "drop") %>%
  dplyr::group_by(ErrorCodes) %>%
  dplyr::mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = ErrorCodes, y = prop, fill = Methods)) +
  geom_col(position = "stack") +
  labs(
    title = "Proportion of Maintenance Methods by ErrorCodes",
    y = "Proportion", x = "ErrorCodes"
  ) +
  theme_minimal()

print(p_meth_err)
ggsave("methods_by_errorcodes.png", p_meth_err, width = 8, height = 5)
