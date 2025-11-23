
# ------------------------------------------------------------
# 3.1 – DIESEL vs GAS MPG TEST
# ------------------------------------------------------------

merged_sub <- merged %>% 
  filter(!is.na(FuelType), !is.na(CityMpg))

# t-test
tt <- t.test(CityMpg ~ FuelType, data = merged_sub)
print(tt)

# Wilcoxon
wil <- wilcox.test(CityMpg ~ FuelType, data = merged_sub)
print(wil)

# ------------------------------------------------------------
# 3.3 ANOVA by DRIVE WHEELS
# ------------------------------------------------------------

merged_sub2 <- merged %>%
  filter(!is.na(DriveWheels), !is.na(CityMpg), !is.na(HighwayMpg)) %>%
  mutate(DriveWheels = factor(DriveWheels))

lm_city <- lm(CityMpg ~ DriveWheels, data = merged_sub2)
anova_city <- anova(lm_city)

# Tukey (base R, no extra package)
if (anova_city$`Pr(>F)`[1] < 0.05) {
  aov_city <- aov(CityMpg ~ DriveWheels, data = merged_sub2)
  print(TukeyHSD(aov_city))
}

# ------------------------------------------------------------
# 3.4 MAINTENANCE JOIN — NO NAMESPACE CONFLICT
# ------------------------------------------------------------

# Filter trouble
trouble_maint <- maint %>% filter(!is.na(ErrorCodes), ErrorCodes != "NoError")
# SAFETY BLOCK — always create eng_clean
if (!exists("eng_clean")) {
  
  # Make sure EngineModel exists
  if ("engine-model" %in% names(auto)) {
    auto <- auto %>% dplyr::rename(EngineModel = `engine-model`)
  }
  
  if (!("EngineModel" %in% names(auto))) {
    stop("EngineModel not found in auto dataset.")
  }
  
  # Remove duplicate EngineModel
  eng_clean <- eng %>% dplyr::distinct(EngineModel, .keep_all = TRUE)
  
  # Rename EngineType → EngineTypes if needed
  if ("EngineType" %in% names(eng_clean)) {
    eng_clean <- eng_clean %>% dplyr::rename(EngineTypes = EngineType)
  }
}
# Join maintenance → auto → engine
maint_joined <- trouble_maint %>%
  left_join(auto %>% dplyr::select(PlateNumber, EngineModel), by = "PlateNumber") %>%
  left_join(eng_clean %>% dplyr::select(EngineModel, EngineTypes), by = "EngineModel")

# Top troubles
top_troubles <- maint_joined %>%
  filter(!is.na(Troubles)) %>%
  count(Troubles, sort = TRUE) %>%
  slice_head(n = 5)

print(top_troubles)

# Trouble by EngineTypes
trouble_by_engine <- maint_joined %>%
  filter(!is.na(Troubles), !is.na(EngineTypes)) %>%
  count(EngineTypes, Troubles) %>%
  group_by(EngineTypes) %>%
  slice_max(order_by = n, n = 5)

print(trouble_by_engine)

# Chi-square test
auto_engine <- auto %>%
  dplyr::select(PlateNumber, EngineModel) %>%
  left_join(eng_clean %>% dplyr::select(EngineModel, EngineTypes), by = "EngineModel") %>%
  mutate(has_trouble = if_else(PlateNumber %in% trouble_maint$PlateNumber, "Yes", "No"))

tbl <- table(auto_engine$EngineTypes, auto_engine$has_trouble)
print(tbl)

if (all(dim(tbl) >= 2)) {
  print(chisq.test(tbl))
}