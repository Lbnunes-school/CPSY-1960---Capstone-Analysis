# Laurence Nunes, CPSY 1960, Fall 2026
# Adapted from course tutorial code

#  define function to load packages
ipak <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
} 

packages <- c("tidyverse","lme4","lmerTest","skimr","janitor","patchwork","scales", "afex", "rstatix", "emmeans", "Hmisc", "knitr", "ggsignif") # list of packages you want to install
ipak(packages) # this line actually runs the function

df_w_raw <- read.csv("capstone_raw_97.csv") # sample data

str(df_w_raw)

# Cleaning & Renaming ----------------------------------------------------------

#Rename question columns to be more descriptive
df_w_clean <- df_w_raw %>% 
  rename(brown_student = Q18,
         class_year = Q17,
         concentration_1 = Q16,
         concentration_2 = Q19,
         low_use_non_stem = Q5_1,
         high_use_non_stem = Q2_1,
         low_use_stem = Q2_1.1,
         high_use_stem = Q2_1.2,
         feedback = Q15)

df_w_clean <- df_w_clean[df_w_clean$Status == "IP Address",]

df_w_clean <- df_w_clean[df_w_clean$Finished == "True",]

df_w_clean <- df_w_clean[df_w_clean$brown_student == "Yes",]

df_w_clean <- df_w_clean[df_w_clean$class_year != "Grad Student",]


# Assign each participant a number
df_w_clean$participant <- 1:nrow(df_w_clean)

#Move the new column from last to first 
df_w_clean <- df_w_clean %>% relocate(participant)

# Recode responses as numeric (the labels were just the numbers themselves for some reason?)

likert_cols <- c("low_use_non_stem","high_use_non_stem","low_use_stem","high_use_stem")

for (col in likert_cols) {
  df_w_clean[[col]] <- as.numeric(df_w_clean[[col]])
}
str(df_w_clean)

#Create new column that states if lower-division (Fresh, soph) or upper-division (jun, senior)
df_w_clean <- df_w_clean %>% mutate(
  year_group = case_when(
    class_year %in% c("2030","2029") ~ "lower-division",
    class_year %in% c("2028", "2027") ~ "upper-division",
  ),
  #make it a factor so that it can be sorted for plot stuffs
  year_group = factor(year_group, levels = c("lower-division", "upper-division"))
)

#Categorize Concentrations as Technical and Non-Technical
stem_majs <- c(
  "Applied Mathematics",
  "Applied Mathematics - Biology",
  "Applied Mathematics - Computer Science",
  "Applied Mathematics - Economics",
  "Archaeology and the Ancient World",
  "Astronomy",
  "Behavioral Decision Sciences",
  "Biochemistry and Molecular Biology",
  "Biology",
  "Biomedical Engineering",
  "Biophysics",
  "Chemical Engineering",
  "Chemical Physics",
  "Chemistry",
  "Cognitive Neuroscience",
  "Cognitive Science",
  "Computational Biology",
  "Computational Neuroscience",
  "Computer Engineering",
  "Computer Science",
  "Computer Science - Economics",
  "Design Engineering",
  "Earth and Planetary Science",
  "Earth Climate and Biology",
  "Economics",
  "Electrical Engineering",
  "Engineering",
  "Engineering and Physics",
  "Environmental Engineering",
  "Environmental Science",
  "Environmental Studies",
  "Environmental Sciences and Studies",
  "Geochemistry and Environmental Chemistry",
  "Geophysics and Climate Physics",
  "Health and Human Biology",
  "Materials Engineering",
  "Mathematics",
  "Mathematics - Computer Science",
  "Mathematics - Economics",
  "Mechanical Engineering",
  "Neuroscience",
  "Physics",
  "Psychology",
  "Public Health",
  "Social Analysis and Research",
  "Statistics"
)

non_stem_majs <-  c(
  "Africana Studies",
  "American Studies",
  "Anthropology",
  "Architecture",
  "Business Entrepreneurship and Organizations",
  "Classics",
  "Comparative Literature",
  "Contemplative Studies",
  "Critical Native American and Indigenous Studies",
  "Development Studies",
  "Early Modern World",
  "East Asian Studies",
  "Education Studies",
  "Egyptology and Assyriology",
  "English",
  "Ethnic Studies",
  "French and Francophone Studies",
  "Gender and Sexuality Studies",
  "German Studies",
  "Hispanic Literatures and Cultures",
  "History",
  "History of Art and Architecture",
  "Independent Concentration",
  "International and Public Affairs",
  "International Relations",
  "Italian Studies",
  "Judaic Studies",
  "Latin American and Caribbean Studies",
  "Linguistics",
  "Literary Arts",
  "Medieval Cultures",
  "Middle Eastern Studies",
  "Modern Culture and Media",
  "Music",
  "Philosophy",
  "Physics and Philosophy",
  "Political Science",
  "Portuguese and Brazilian Studies",
  "Public Policy",
  "Religious Studies",
  "Science, Technology, and Society",
  "Slavic Studies",
  "Sociology",
  "South Asian Studies",
  "Theatre Arts and Performance Studies",
  "Urban Studies",
  "Visual Arts"
)

df_w_clean <- df_w_clean %>% mutate(
  stem_status = case_when(
    (concentration_1 %in% stem_majs & concentration_2 %in% non_stem_majs) 
      | (concentration_2 %in% stem_majs & concentration_1 %in% non_stem_majs)  ~ "mixed",
    concentration_1 %in% stem_majs ~ "stem",
    concentration_1 %in% non_stem_majs ~ "non-stem",
  ),
  stem_status = factor(stem_status, levels = c("stem", "non-stem","mixed"))
)

# Conversion to long ----------------------------------------------------------
# Convert to long for further analysis
# The valyes in "low_use_non_stem" & etc, will go into the severity_col. 
# Two other columns will store the names of the original colummns as their value, which is cool!
df_l <- df_w_clean %>% pivot_longer(
  cols = c(low_use_non_stem, high_use_non_stem, low_use_stem, high_use_stem),
  names_to = c("use_intensity","use_subject"),
  names_pattern = "^(low_use|high_use)_(non_stem|stem)$",
  values_to = "severity",
) %>% #populate the "use_intensity" and other new column 
  mutate(
    #fill these columns. 
    use_intensity = factor(
      use_intensity,
      levels = c("high_use", "low_use"),
    ),
    use_subject = factor(
      use_subject,
      levels = c("non_stem", "stem"),
    ),
  )

# Descriptive Stats ----------------------------------------------------------

# Number of participants
num_participants <- length(unique(df_w_clean$participant))

# Class year breakdown
num_freshmen <- length(which(df_w_clean$class_year == "2030"))
num_sophomores <- length(which(df_w_clean$class_year == "2029"))
num_juniors <- length(which(df_w_clean$class_year == "2028"))
num_seniors <- length(which(df_w_clean$class_year == "2027"))

num_lower_div <- length(which(df_w_clean$year_group == "lower-division"))
num_upper_div <- length(which(df_w_clean$year_group == "upper-division"))

#Stem vs Non-stem vs Mixed
num_stem <- length(which(df_w_clean$stem_status == "stem"))
num_non_stem <- length(which(df_w_clean$stem_status == "non-stem"))
num_mixed <- length(which(df_w_clean$stem_status == "mixed"))

# Creating cool tables ----------------------------------------------------------
#Mostly good to see for reference but not essential
summary_tbl <- df_l %>%
  group_by(year_group, stem_status, use_subject, use_intensity) %>%
  summarise(
    num_responses = n(),
    avg = mean(severity),
    sd = sd(severity),
    mdn = median(severity)
  )

df_avgs <- df_l %>%
  group_by(participant, year_group, stem_status) %>%
  summarise(
    avg_severity = mean(severity), 
    .groups = "drop"
  )

df_year_group <- df_avgs %>%
  group_by(year_group) %>%
  summarise(
    num = n(), 
    avg = mean(avg_severity), 
    sd = sd(avg_severity),
    mdn = median(avg_severity)
  )

df_stem_status <- df_avgs %>%
  group_by(stem_status) %>%
  summarise(
    n = n(), 
    avg = mean(avg_severity), 
    sd = sd(avg_severity),
    mdn = median(avg_severity)
  )

df_scenarios <- df_l %>%
  group_by(use_subject, use_intensity) %>%
  summarise(
    n  = n(),
    avg  = mean(severity),
    sd = sd(severity),
    .groups = "drop"
  )

df_l %>%
  count(severity, sort = FALSE) %>%
  arrange(n)

combos_24 <- expand_grid(
  `Class Year` = c("Lower-Division", "Upper-Division"),
  `Concentration` = c("STEM", "Non-STEM", "Mixed"),
  `Use Intensity` = c("Low Intensity", "High Intensity"),
  `Assessment Type` = c("Essay", "Problem Set")
) %>%
  mutate(Combination = row_number(), .before = 1)

kable(combos_24, caption = "All 24 Factor Combinations (2 × 3 × 2 × 2)")

# Analyses ----------------------------------------------------------
#mixed anova for between and within subjects analysis
anova_mod <- aov_ez(
  id = "participant",
  dv = "severity",
  data = df_l,
  between = c("year_group", "stem_status"),
  within = c("use_subject", "use_intensity"),
  type = 3
)

anova_mod

#use subjet and intensity were the only significant factors. 
#What was causing this effect? 
emmeans_scenarios <- emmeans(anova_mod, ~ use_subject * use_intensity)
emmeans_scenarios

pairs(emmeans(anova_mod, ~ use_subject | use_intensity), adjust = "holm")
pairs(emmeans(anova_mod, ~ use_intensity | use_subject), adjust = "holm")

#confirm to see if everything in the same between just use_subject and intensity
anova_2x2 <- aov_ez(
  id = "participant",
  dv = "severity",
  data = df_l,
  within = c("use_subject", "use_intensity"),
)

anova_2x2

emm_2x2 <- emmeans(anova_2x2, ~ use_subject * use_intensity)
emm_2x2

pairs(emmeans(anova_2x2, ~ use_subject | use_intensity), adjust = "holm")
pairs(emmeans(anova_2x2, ~ use_intensity | use_subject), adjust = "holm")

#Look at the effects of Concentration (non significant)
emm_stem_status <- emmeans(anova_mod, ~ stem_status)
emm_stem_status

pairs(emm_stem_status, adjust = "holm")

#look at the effects of Concentration and the interactions with subject and intensity
emm_3way <- emmeans(anova_mod, ~ stem_status * use_subject * use_intensity)
emm_3way

pairs(emmeans(anova_mod, ~ stem_status | use_subject * use_intensity), adjust = "holm")
pairs(emmeans(anova_mod, ~ use_subject | stem_status * use_intensity), adjust = "holm")

# Graphs and such ----------------------------------------------------------
intensity_fig <- ggplot(
  df_l, 
  aes(use_subject, severity, fill = use_subject)) + 
  facet_grid(~ use_intensity, labeller = as_labeller(c("low_use" = "Low-Use Chat Log", "high_use" = "High-Use Chat Log"))) +
  stat_summary(fun = mean, geom = "bar") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.2) + 
  scale_x_discrete(labels = c("non_stem" = "Essay", "stem" = "Problem Set")) +
  labs(x = "Chat Log Subject", y = "Average Severity Rating") + 
  theme(axis.title = element_text(size = 12, face = "bold"), legend.position = "none")

print(intensity_fig)
ggsave("intensity figure.png")

# Make a table so that I can change the names of each row for graph clarity
anova_tbl <- as.data.frame(anova_mod$anova_table) %>%
  rownames_to_column(var = "Effect_raw") %>%
  mutate(
    Effect = recode(
      Effect_raw,
      "use_intensity" = "Use Intensity",
      "use_subject" = "Use Subject",
      "stem_status" = "Concentration",
      "year_group" = "Class Year",
      "use_subject:use_intensity" = "Subject × Intensity",
      "stem_status:use_intensity" = "Concentration × Intensity",
      "stem_status:use_subject" = "Concentration × Subject",
      "year_group:use_intensity" = "Year × Intensity",
      "year_group:use_subject" = "Year × Subject",
      "year_group:stem_status" = "Year × Concentration",
      "stem_status:use_subject:use_intensity" = "Concentration × Subject × Intensity",
      "year_group:use_subject:use_intensity" = "Year × Subject × Intensity",
      "year_group:stem_status:use_intensity" = "Year × Concentration × Intensity",
      "year_group:stem_status:use_subject" = "Year × Concentration × Subject",
      "year_group:stem_status:use_subject:use_intensity" = "4-Way Interaction"
    ),
    sig_status = ifelse(`Pr(>F)` < 0.05, "p < .05", "n.s.")
  )

effect_fig <- ggplot(
  anova_tbl,
  aes(x = reorder(Effect, ges), y = ges, fill = sig_status)) +
  geom_col(width = 0.55) +
  coord_flip() +
  scale_fill_manual(values = c("p < .05" = "#1f4e78", "n.s." = "#b0b7bc"), name = "Significance") +
  labs(x = NULL, y = "Generalized Eta-Squared (ges)") +
  theme_classic(base_size = 12) +
  theme(legend.position = "top")

print(effect_fig)
ggsave("effect_fig.png")