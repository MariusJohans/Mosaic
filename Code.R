
##=============================================================================
##
## Marius O. Johansen, 2026
##
## This code was written in  RStudio 2022.07.1+554 "Spotted Wakerobin"
## release. Functions and package compatibility may be subject to
## change. 
##
##=============================================================================

## Libraries
pkgs <- c(
  "readxl", "dplyr", "ggplot2", "viridis", "tidyr", "nnet", "forcats", 
  "ggeffects", "rcompanion", "writexl"
  )
for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

df <- read_excel("Data.xlsx", col_names = TRUE)
df <- df %>%
  mutate(
    year_group = case_when(
      Year >= 2001 & Year <= 2005 ~ "2001-2005",
      Year >= 2006 & Year <= 2010 ~ "2006-2010",
      Year >= 2011 & Year <= 2015 ~ "2011-2015",
      Year >= 2016 & Year <= 2020 ~ "2016-2020",
      Year >= 2021 & Year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    )
  )
df$year_group <- factor(df$year_group,
                        levels = c("2001-2005", "2006-2010", "2011-2015",
                                   "2016-2020", "2021-2025"))

##=============================================================================
##
## Proportion - Qualitative vs quantitative over time
##
##=============================================================================

df <- df %>%
  mutate(Method = tolower(Method))
method_data <- df %>%
  group_by(Year, Method) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Year) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup() %>%
  complete(Year, Method, fill = list(n = 0, prop = 0))

ggplot(method_data, aes(x = Year, y = prop, fill = Method)) +
  geom_area(alpha = 0.8) +
  scale_fill_manual(values = c(
    "qualitative"  = "#4D4D4D",
    "quantitative" = "#BDBDBD",
    "mixed"        = "#4D4D6D"
  )) +
  geom_area(alpha = 0.9, color = "white", size = 0.3) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Year",
    y = "Proportion",
    fill = "Method",
    title = "Methodological trends over time"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top",
    legend.title = element_blank()
  )

##=============================================================================
##
## Heatmap - Topic over time
##
##=============================================================================

df <- read_excel("Data.xlsx", col_names = TRUE)

## Remove rare topics (n < 2)
df <- df %>%
  group_by(Topic) %>%
  filter(n() >= 2) %>%
  ungroup()

df <- df %>%
  mutate(
    year_group = case_when(
      Year >= 2001 & Year <= 2005 ~ "2001-2005",
      Year >= 2006 & Year <= 2010 ~ "2006-2010",
      Year >= 2011 & Year <= 2015 ~ "2011-2015",
      Year >= 2016 & Year <= 2020 ~ "2016-2020",
      Year >= 2021 & Year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    )
  )
df$year_group <- factor(df$year_group,
                        levels = c("2001-2005", "2006-2010", "2011-2015",
                                   "2016-2020", "2021-2025"))
## Compute proportions
heat_data <- df %>%
  group_by(year_group, Topic) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(year_group) %>%
  mutate(prop = n / sum(n))
S1_topic <- tab_from_heat(heat_data, "Topic")
N1 <- heat_data %>% ungroup() %>% group_by(year_group) %>% summarise(N = sum(n))
heat_data$Topic <- factor(heat_data$Topic,
                          levels = rev(sort(unique(heat_data$Topic))))
top_topics <- df %>%
  count(Topic) %>%
  slice_max(n, n = 10) %>%
  pull(Topic)

df <- df %>%
  mutate(Topic = ifelse(Topic %in% top_topics, Topic, "Other"))

## Heatmap - Topic over time
ggplot(heat_data, aes(x = year_group, y = Topic, fill = prop)) +
  geom_tile(color = "white") +
  scale_fill_gradientn(
    colours = c("white", "skyblue", "orange", "red")
  ) +
  theme_minimal() +
  labs(
    x = "Year group",
    y = "Topic",
    fill = "Proportion",
    title = "Distribution of thesis topics over time"
  ) +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank())

##=============================================================================
##
## Heatmap - Theory over time
##
##=============================================================================

df <- read_excel("Data.xlsx", col_names = TRUE)

df <- df %>%
  group_by(Theory) %>%
  filter(n() >= 2) %>%
  ungroup()

df <- df %>%
  mutate(
    year_group = case_when(
      Year >= 2001 & Year <= 2005 ~ "2001-2005",
      Year >= 2006 & Year <= 2010 ~ "2006-2010",
      Year >= 2011 & Year <= 2015 ~ "2011-2015",
      Year >= 2016 & Year <= 2020 ~ "2016-2020",
      Year >= 2021 & Year <= 2025 ~ "2021-2025",
      TRUE ~ NA_character_
    )
  )
df$year_group <- factor(df$year_group,
                        levels = c("2001-2005", "2006-2010", "2011-2015",
                                   "2016-2020", "2021-2025"))
## Compute proportions
heat_data <- df %>%
  filter(Theory != "No perspective") %>%
  group_by(year_group, Theory) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(year_group) %>%
  mutate(prop = n / sum(n))

heat_data$Theory <- factor(heat_data$Theory,
                          levels = rev(sort(unique(heat_data$Theory))))
S2_theory <- tab_from_heat(heat_data, "Theory")
N2 <- heat_data %>% ungroup() %>% group_by(year_group) %>% summarise(N = sum(n))
top_theory <- df %>%
  count(Theory) %>%
  slice_max(n, n = 15) %>%
  pull(Theory)

S3_gender <- df %>%
  count(Topic, Gender) %>%
  group_by(Topic) %>%
  mutate(cell = sprintf("%d (%.1f%%)", n, 100 * n / sum(n))) %>%
  ungroup() %>%
  dplyr::select(Topic, Gender, cell) %>%
  pivot_wider(names_from = Gender, values_from = cell, values_fill = "0 (0.0%)") %>%
  left_join(count(df, Topic, name = "Total_n"), by = "Topic") %>%
  arrange(Topic)

df <- df %>%
  mutate(Theory = ifelse(Theory %in% top_theory, Theory, "Other"))

## Heatmap - Theory over time
ggplot(heat_data, aes(x = year_group, y = Theory, fill = prop)) +
  geom_tile(color = "white") +
  scale_fill_gradientn(
    colours = c("white", "skyblue", "orange", "red")
  ) +
  theme_minimal() +
  labs(
    x = "Year group",
    y = "Topic",
    fill = "Proportion",
    title = "Distribution of theoretical themes over time"
  ) +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank())

##=============================================================================
##
## Model checks
##
##=============================================================================

df <- read_excel("Data.xlsx", col_names = TRUE)

df_model <- df %>%
  filter(Theory != "No perspective") %>%
  mutate(Theory = trimws(Theory))

df <- df %>%
  group_by(Topic) %>%
  filter(n() >= 2) %>%
  ungroup()

topic_gender <- df %>%
  group_by(Gender, Topic) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Gender) %>%
  mutate(prop = n / sum(n))

ggplot(topic_gender, aes(x = Gender, y = Topic, fill = prop)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(option = "C") +
  labs(
    x = "Gender",
    y = "Topic",
    fill = "Proportion",
    title = "Distribution of thesis topics by gender"
  ) +
  theme_minimal()

topic_gender_diff <- topic_gender %>%
  select(Gender, Topic, prop) %>%
  pivot_wider(names_from = Gender, values_from = prop, values_fill = 0) %>%
  mutate(diff = F - M)

ggplot(topic_gender_diff, aes(x = diff, y = Topic)) +
  geom_col() +
  labs(
    x = "Difference (female - male)",
    y = "Topic",
    title = "Gender differences in thesis topics"
  ) +
  theme_minimal()

df_model <- df %>%
  mutate(
    motivation_topic = ifelse(Topic == "Motivation", 1, 0),
    Gender_bin = ifelse(Gender == "F", 1, 0)
  )
glm(motivation_topic ~ Gender_bin, family = binomial, data = df_model)

table(df$Theory, df$Supervisor)
table(df$Topic,  df$Supervisor)
chisq.test(df$Theory, df$Supervisor)
chisq.test(df$Topic,  df$Supervisor)
chisq.test(df$Theory, df$Supervisor)$expected

cramerV(df$Theory, df$Supervisor)
cramerV(df$Topic,  df$Supervisor)

## ChiSq assumptions
df$Sup2 <- fct_lump_min(factor(df$Supervisor), min = 5, other_level = "Other")
df$Top2 <- fct_lump_min(factor(df$Topic),      min = 5, other_level = "Other")
df$The2 <- fct_lump_min(factor(df$Theory),     min = 5, other_level = "Other")

tab2 <- table(df$The2, df$Sup2)

## Check expected counts 
chi2 <- suppressWarnings(chisq.test(tab2)); mean(chi2$expected < 5)

## Monte Carlo p-value 
set.seed(1)
chisq.test(tab2, simulate.p.value = TRUE, B = 10000)

## Bias-corrected effect size
rcompanion::cramerV(tab2, bias.correct = TRUE)

## Descriptive 
tab_from_heat <- function(d, var) {
  d <- d %>% ungroup() %>%
    rename(Category = all_of(var)) %>%
    mutate(Category = as.character(Category))
  d %>%
    mutate(cell = sprintf("%d (%.1f%%)", n, 100 * prop)) %>%
    dplyr::select(Category, year_group, cell) %>%
    pivot_wider(names_from = year_group, values_from = cell,
                values_fill = "0 (0.0%)") %>%
    left_join(d %>% group_by(Category) %>% summarise(Total_n = sum(n)),
              by = "Category") %>%
    arrange(Category)
}

## Descriptive
write_xlsx(list(S1_Topic_by_period = S1_topic, S2_Theory_by_period = S2_theory,
                S3_Topic_by_gender = S3_gender,
                N_per_period_topics = N1, N_per_period_theory = N2),
           "Supplementary.xlsx")

##=============================================================================
##
## END
##
##=============================================================================

