install.packages(c("readxl", "lubridate", "tidycmprsk", "survival", "cmprsk","plotcmprsk", "palmerpenguins"))




library("readxl")
library(ggsurvfit)
library(gtsummary)
library(tidycmprsk)
library(dplyr)
library(survival)
library(ggplot2)
library(cowplot)
library(patchwork)
#library(palmerpenguins)

#reading excel file#
dcis_cvd <- read_excel("C:\\Users\\zakariz1\\Downloads\\CVD\\dcis_cvd_cleaned_2024_07_01.xlsx")
dcis_cvd[is.na(dcis_cvd)] = 0

# vector with the original 'newrace' values
original_newrace <- c(0, 1, 2, 3, 4, 5)
# Abbreviated labels
newrace_labels <- c(
  'NH White',   
  'Hispanic (All Races)',
  'NH AI/AN',  
  'NH Asian American',
  'NH Native Hawaiian/Other Pacific Islander',
  'NH Black'  
)
# Recode 'newrace' using factor with specified levels
dcis_cvd$race_ethnicity_new <- factor(dcis_cvd$race_ethnicity_new, levels = original_newrace, labels = newrace_labels)

# vector with the original 'income' values
original_income <- c(0, 1, 2, 3, 4)

#values labels
income_labels <- c('$50,000 or Less', '$50,000-$59,999', '$60,000-$69,999', '$70,000-$74,999', '$75,000+')

# Recode 'income' using factor with specified levels
dcis_cvd$recoded_income <- factor(dcis_cvd$recoded_income, levels = original_income, labels = income_labels)


dcis_cvd$newrurality <- factor(dcis_cvd$newrurality,
                               levels = c(0,1,2,3,4),
                               labels = c("Counties in nonmetro, not adj", 
                                          "Counties in nonmetro, pop adj", 
                                          "Metro lt pop 250K", 
                                          "Metro pop 250K-1M", 
                                          "Metro pop >1M"))

dcis_cvd <- 
  dcis_cvd %>% 
  mutate(
    Overall_CVD = as.factor(Overall_CVD),
    heart_disease = as.factor(heart_disease),
    cerebrovascular_disease = as.factor(cerebrovascular_disease),
    breast_cancer = as.factor(breast_cancer),
    othermortality = as.factor(othermortality),
    race_ethnicity_new = as.factor(race_ethnicity_new),
    recoded_income = as.factor(recoded_income),
    newrurality = as.factor(newrurality),
    num_recoded_income = as.numeric(recoded_income),
    pyt_v2 = pyt,
    pyt_v2 = ifelse(pyt_v2 == 0, 0.000001, pyt_v2),  #Replace pyt_v2 with 0.000001 if pyt equals 0
    pyt12 = pyt_v2 + 1, #adding 12 months lag to pyt
    
  )

sum <- dcis_cvd %>%
  group_by(yrdx1) %>%
  summarize(pyt_sum = sum(persontime))
print (sum)

#Creating overall cvd status competing risks
dcis_cvd$status_cvd <- ifelse(dcis_cvd$Alive == 1, 0,  # 0 = alive
                              ifelse(dcis_cvd$Overall_CVD == 1, 1,  # 1 = died from CVD
                                     ifelse(dcis_cvd$Alive == 0, 2, NA)))  # 2 = dead from other causes

status_cvd_table <- addmargins(table(dcis_cvd$status_cvd, useNA = "always"))
print(status_cvd_table)

### Creating disease of heart status competing risks #########
dcis_cvd$status_hd <- ifelse(dcis_cvd$Alive == 1, 0,  # 0 = alive
                             ifelse(dcis_cvd$heart_disease == 1, 1,  # 1 = died from heart disease
                                    ifelse(dcis_cvd$Alive == 0, 2, NA)))  # 2 = dead from other causes

status_hd_table <- addmargins(table(dcis_cvd$status_hd, useNA = "always"))
print(status_hd_table)

### Creating cerebrovascular disease status for competing risks #########
dcis_cvd$status_cbvd <- ifelse(dcis_cvd$Alive == 1, 0,  # 0 = alive
                               ifelse(dcis_cvd$cerebrovascular_disease == 1, 1,  # 1 = died from cerebrovascular_disease
                                      ifelse(dcis_cvd$Alive == 0, 2, NA)))  # 2 = dead from other causes

status_cbvd_table <- addmargins(table(dcis_cvd$status_cbvd, useNA = "always"))
print(status_cbvd_table)

### Creating cerebrovascular disease status for competing risks #########
dcis_cvd$status_bc <- ifelse(dcis_cvd$Alive == 1, 0,  # 0 = alive
                             ifelse(dcis_cvd$breast_cancer == 1, 1,  # 1 = died from breast cancer
                                    ifelse(dcis_cvd$Alive == 0, 2, NA)))  # 2 = dead from other causes

status_bc_table <- addmargins(table(dcis_cvd$status_bc, useNA = "always"))
print(status_bc_table)

### Creating other causes variable for competing risks #########
dcis_cvd$status_othermort <- ifelse(dcis_cvd$Alive == 1, 0,  # 0 = alive
                                    ifelse(dcis_cvd$othermortality == 1, 1,  # 1 = died from heart disease
                                           ifelse(dcis_cvd$Alive == 0, 2, NA)))  # 2 = dead from other causes

#Specifying categorical variables
dcis_cvd <- dcis_cvd %>%
  mutate(
    across(c("status_cvd", "status_hd", "status_cbvd", "status_bc","status_othermort"), as.factor))
#################Subset Datasets ###########

#Subset data for age groups <65 and >=65
dcis_cvd_under_65 <- dcis_cvd %>%
  filter(agegroup == 0)

dcis_cvd_over_65 <- dcis_cvd %>%
  filter(agegroup == 1)

#Subset race and ethnicity, excluding NH AI/AN results#
filtered_data <- dcis_cvd %>%
  filter(race_ethnicity_new != 'NH AI/AN')

#Subset age groups dataset excludig NH/AI results#
filtered_data_under <- dcis_cvd_under_65 %>%
  filter(race_ethnicity_new != 'NH AI/AN')
filtered_data_over <- dcis_cvd_over_65 %>%
  filter(race_ethnicity_new != 'NH AI/AN')







######### Combined/Plot Re-Arrangment ########

p1 <- cuminc(Surv(pyt, status_cvd) ~ recoded_income, data = dcis_cvd) |> 
  ggcuminc(linewidth = 0.8) +
  xlim(c(0, 18))+
  ylim(c(0, 0.15))+
  add_risktable(
    risktable_stats = "{n.risk} ({cum.event})",
    stats_label = list(
      n.risk = "At risk",
      cum.event = "events"
    ))+
  theme(panel.grid.major = element_blank(),  # Remove major grid
        panel.grid.minor = element_blank())+  # Remove minor grid
  labs(
    x = "Time since index date (years)",
    y = "Cumulative incidence",
    color = "County level median household income") +
  theme(legend.position = "none")
#Heart Disease
p2 <- cuminc(Surv(pyt, status_hd) ~ recoded_income, data = dcis_cvd) |> 
  ggcuminc(linewidth = 0.8) +
  xlim(c(0, 18))+
  ylim(c(0, 0.15))+
  add_risktable(
    risktable_stats = "{n.risk} ({cum.event})",
    stats_label = list(
      n.risk = "At risk",
      cum.event = "events"
    ))+
  theme(panel.grid.major = element_blank(),  
        panel.grid.minor = element_blank())+  
  labs(
    x = "Time since index date (years)",
    y = "Cumulative incidence",
    color = "County level median household income") +
  theme(legend.position = "none")

#Cerebrovascular Disease 
p3 <- cuminc(Surv(pyt, status_cbvd) ~ recoded_income, data = dcis_cvd) |> 
  ggcuminc(linewidth = 0.8) +
  xlim(c(0, 18))+
  ylim(c(0, 0.15))+
  add_risktable(
    risktable_stats = "{n.risk} ({cum.event})",
    stats_label = list(
      n.risk = "At risk",
      cum.event = "events"
    ))+
  theme(panel.grid.major = element_blank(),  # Remove major grid
        panel.grid.minor = element_blank())+  # Remove minor grid
  labs(
    x = "Time since index date (years)",
    y = "Cumulative incidence",
    color = "County level median household income") +
  theme(legend.position = "none")

#Combine plot with the addrisk tables#
require ("survminer")
legend_b <- get_legend(p1 + guides(color = guide_legend(nrow=2))+
                         theme(legend.position = "right"))

list(
  ggsurvfit::ggsurvfit_build(p1),
  ggsurvfit::ggsurvfit_build(p2),
  ggsurvfit::ggsurvfit_build(p3)
) |> 
  wrap_plots()+legend_b

## Combined plot without the atRisk table##
theme_set(
  theme_classic(base_size = 8, base_family = "Arial")
)

# Arrange the three plots in a single row with removed panel border and gridlines
prow <- plot_grid(
  p1 + theme(legend.position="none"),
  p2 + theme(legend.position="none"),
  p3 + theme(legend.position = "none"),
  align = 'vh',
  labels = c("A", "B", "C"),
  hjust = c(0, 0, 0),
  nrow = 1
)
prow


legend_b <- get_legend(
  p1 + 
    guides(color = guide_legend(nrow = 1)) +
    theme(legend.position = "bottom",
          legend.justification = "center")
)


plot_grid(prow, legend_b, ncol = 1, rel_heights = c(1, .05))


