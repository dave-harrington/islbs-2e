
setwd("~/repos/islbs-2e/data")

# code adapted from Claude
# install.packages("nhanesA")  # if not already installed
library(nhanesA)

# 2021-2023 cycle uses suffix "_L"
cycle <- "L"

# Demographics table: contains sex (RIAGENDR) and MEC exam weight (WTMEC2YR)
demo <- nhanes(paste0("DEMO_", cycle)) %>%
  select(SEQN, 
         RIAGENDR, 
         WTMEC2YR, 
         SDMVPSU, 
         SDMVSTRA,
         RIDAGEYR,
         RIDRETH3,
         INDFMPIR)

# Diabetes questionnaire: contains diagnosis question (DIQ010)
diq <- nhanes(paste0("DIQ_", cycle)) %>%
  select(SEQN,
         DIQ010)

bmx  <- nhanes("BMX_L") |> 
  select(SEQN,
         BMXHT,
         BMXWT) # Body Measures

# Merge on the respondent sequence number (SEQN)
nhanes_diabetes <- demo %>%
    inner_join(diq, by = "SEQN") %>%
    inner_join(bmx, by = "SEQN")


# Translate numeric codes to text labels using NHANES codebook
nhanes_diabetes <- nhanesTranslate(paste0("DEMO_", cycle), 
                                   c("RIAGENDR",
                                     "WTMEC2YR", 
                                     "SDMVPSU", 
                                     "SDMVSTRA",
                                     "RIDAGEYR",
                                     "RIDRETH3",
                                     "INDFMPIR"),
                                   data = nhanes_diabetes)
nhanes_diabetes <- nhanesTranslate(paste0("DIQ_", cycle), "DIQ010", data = nhanes_diabetes)

# Clean to a two-level factor for the diagnosis variable
nhanes_clean <- nhanes_diabetes %>%
  filter(DIQ010 %in% c("Yes", "No")) %>%
  mutate(
    diabetes   = factor(DIQ010, levels = c("Yes", "No")),
    sex = factor(RIAGENDR), 
    age = RIDAGEYR,
    age_lt_65 = age <= 65 
  )

# ---- Pseudo-population resampling ----
# Resample with replacement, with selection probability proportional to
# the MEC exam weight (WTMEC2YR), to create an approximately
# self-weighting ("representative") pseudo-sample. This lets you treat
# the resulting dataset as if it were an ordinary simple random sample
# for illustrating the basic bootstrap with `infer`.

set.seed(4567)  # for reproducibility

pseudo_nhanes <- nhanes_clean %>%
  slice_sample(n = 11452, weight_by = WTMEC2YR, replace = TRUE)



# Quick check: compare weighted vs. unweighted proportions
nhanes_clean %>%
  summarise(prop_diabetes_unweighted = mean(diabetes == "Yes"))

pseudo_nhanes %>%
  summarise(prop_diabetes_pseudo = mean(diabetes == "Yes"))

nhanes_diabetes <- pseudo_nhanes

save(nhanes_diabetes, file = "nhanes_diabetes.Rdata")

# smaller sample for examples

set.seed(1234)
nhanes_diabetes_500 <- nhanes_diabetes |> 
  filter(RIDAGEYR >= 18) |> 
  slice_sample(n = 500, replace = TRUE)

save(nhanes_diabetes_500, file = "nhanes_diabetes_500.Rdata")

nhanes_diabetes_1000 <- nhanes_diabetes |> 
  filter(RIDAGEYR >= 18) |> 
  slice_sample(n = 1000, replace = TRUE)

save(nhanes_diabetes_1000, file = "nhanes_diabetes_1000.Rdata")

nhanes_diabetes_2000 <- nhanes_diabetes |> 
  filter(RIDAGEYR >= 18) |> 
  slice_sample(n = 2000, replace = TRUE)

save(nhanes_diabetes_2000, file = "nhanes_diabetes_2000.Rdata")

# create simpler data for bootstrap lab
# 
nhanes_diabetes_lab <- nhanes_diabetes_500 |> 
  select(diabetes,
         sex,
         age)
save(nhanes_diabetes_lab, file = "nhanes_diabetes_lab.Rdata")
