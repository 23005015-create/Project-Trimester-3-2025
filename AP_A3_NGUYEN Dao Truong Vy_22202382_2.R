# --- 2.1 Merge engine info with auto dataset ---
# Standardize column names in auto
if ("EngineModel" %in% names(auto)) {
  # OK
} else if ("engine-model" %in% names(auto)) {
  names(auto)[names(auto) == "engine-model"] <- "EngineModel"
} else {
  stop("EngineModel linking column not found in Automobile dataset.")
}

# Eliminate duplicate EngineModel in eng to avoid many-to-many
eng_unique <- eng %>% distinct(EngineModel, .keep_all = TRUE)

# Join
merged <- left_join(auto, eng_unique, by = "EngineModel")

# --- 2.2 Fix EngineType column ---
# Change EngineType → EngineTypes to match the code
eng_unique <- eng_unique %>% rename(EngineTypes = EngineType)
merged <- merged %>% rename(EngineTypes = EngineType)

# --- Horsepower distribution by Engine Type ---
p2 <- ggplot(merged, aes(x = Horsepower, fill = EngineTypes)) +
  geom_histogram(position = "identity", alpha = 0.4, binwidth = 10) +
  facet_wrap(~EngineTypes, scales = "free_y") +
  labs(title = "Horsepower distribution by EngineTypes",
       x = "Horsepower", y = "Count") +
  theme_minimal()

print(p2)
ggsave("horsepower_by_engine_type.png", p2, width = 12, height = 8)

# --- 2.3 Engine Size Grouping ---
merged <- merged %>%
  mutate(EngineSizeGroup = case_when(
    EngineSize >= 60 & EngineSize <= 90 ~ "60-90",
    EngineSize >= 91 & EngineSize <= 190 ~ "91-190",
    EngineSize >= 191 & EngineSize <= 299 ~ "191-299",
    EngineSize >= 300 ~ "300+",
    TRUE ~ "Unknown"
  ),
  EngineSizeGroup = factor(EngineSizeGroup,
                           levels = c("60-90","91-190","191-299","300+","Unknown"))
  )

p3 <- ggplot(merged, aes(x = Horsepower, fill = EngineSizeGroup)) +
  geom_histogram(position = "identity", alpha = 0.4, binwidth = 10) +
  facet_wrap(~EngineSizeGroup, scales = "free_y") +
  labs(title = "Horsepower distribution by Engine Size Groups",
       x = "Horsepower", y = "Count") +
  theme_minimal()

print(p3)
ggsave("horsepower_by_enginesizegroup.png", p3, width = 12, height = 8)
