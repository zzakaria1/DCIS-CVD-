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
dcis_cvd[is.na(dcis_cvd)] = 0 #for event (1,0)

dcis_dat1 <- dcis_cvd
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
dcis_dat1$race_ethnicity_new <- factor(dcis_dat1$race_ethnicity_new, levels = original_newrace, labels = newrace_labels)

# vector with the original 'income' values
original_income <- c(0, 1, 2, 3, 4)

#values labels
income_labels <- c('$50,000 or Less', '$50,000-$59,999', '$60,000-$69,999', '$70,000-$74,999', '$75,000+')

# Recode 'income' using factor with specified levels
dcis_dat1$recoded_income <- factor(dcis_dat1$recoded_income, levels = original_income, labels = income_labels)


dcis_dat1$newrurality_f <- factor(dcis_dat1$newrurality,
                               levels = c(0,1,2,3,4),
                               labels = c("Nonmetro, not adj", 
                                          "Nonmetro, adj", 
                                          "Metro <250K", 
                                          "Metro 250K-1M", 
                                          "Metro >1M"))

dcis_dat1 <- 
  dcis_dat1 %>% 
  mutate(
    Overall_CVD = as.factor(Overall_CVD),
    heart_disease = as.factor(heart_disease),
    cerebrovascular_disease = as.factor(cerebrovascular_disease),
    breast_cancer = as.factor(breast_cancer),
    othermortality = as.factor(othermortality),
    race_ethnicity_new = as.factor(race_ethnicity_new),
    recoded_income = as.factor(recoded_income),
    num_recoded_income = as.numeric(recoded_income),
    pyt_v2 = pyt,
    pyt_v2 = ifelse(pyt_v2 == 0, 0.000001, pyt_v2),
    pyt12 = pyt_v2 + 1,#adding 12 months lag to pyt
    
  )

sum <- dcis_dat1 %>%
  group_by(yrdx1) %>%
  summarize(pyt_sum = sum(persontime))
print (sum)

#Creating overall cvd status competing risks
dcis_dat1$status_cvd <- ifelse(dcis_dat1$Alive == 1, 0,  # 0 = alive
                              ifelse(dcis_dat1$Overall_CVD == 1, 1,  # 1 = died from CVD
                                     ifelse(dcis_dat1$Alive == 0, 2, NA)))  # 2 = died from other causes

status_cvd_table <- addmargins(table(dcis_dat1$status_cvd, dcis_dat1$Overall_CVD, useNA = "always"))
print(status_cvd_table)

### Creating disease of heart status competing risks #########
dcis_dat1$status_hd <- ifelse(dcis_dat1$Alive == 1, 0,  # 0 = alive
                             ifelse(dcis_dat1$heart_disease == 1, 1,  # 1 = died from heart disease
                                    ifelse(dcis_dat1$Alive == 0, 2, NA)))  # 2 = died from other causes

status_hd_table <- addmargins(table(dcis_dat1$status_hd, useNA = "always"))
print(status_hd_table)

### Creating cerebrovascular disease status for competing risks #########
dcis_dat1$status_cbvd <- ifelse(dcis_dat1$Alive == 1, 0,  # 0 = alive
                               ifelse(dcis_dat1$cerebrovascular_disease == 1, 1,  # 1 = died from cbvd
                                      ifelse(dcis_dat1$Alive == 0, 2, NA)))  # 2 = died from other causes

status_cbvd_table <- addmargins(table(dcis_dat1$status_cbvd, useNA = "always"))
print(status_cbvd_table)

### Creating cerebrovascular disease status for competing risks #########
dcis_dat1$status_bc <- ifelse(dcis_dat1$Alive == 1, 0,  # 0 = alive
                             ifelse(dcis_dat1$breast_cancer == 1, 1,  # 1 = died from breast cancer
                                    ifelse(dcis_dat1$Alive == 0, 2, NA)))  # 2 = died from other causes

status_bc_table <- addmargins(table(dcis_dat1$status_bc, useNA = "always"))
print(status_bc_table)

### Creating other causes variable for competing risks #########
dcis_dat1$status_othermort <- ifelse(dcis_dat1$Alive == 1, 0,  # 0 = alive
                                    ifelse(dcis_dat1$othermortality == 1, 1,  # 1 = died from other mortality
                                           ifelse(dcis_dat1$Alive == 0, 2, NA)))  # 2 = died from other causes

#Specifying categorical variables
dcis_dat1 <- dcis_dat1 %>%
  mutate(
    across(c("status_cvd", "status_hd", "status_cbvd", "status_bc","status_othermort"), as.factor))
#################Subset Datasets ###########

#Subset data for age groups <65 and >=65
dcis_dat1_under_65 <- dcis_dat1 %>%
  filter(agegroup == 0)

dcis_dat1_over_65 <- dcis_dat1 %>%
  filter(agegroup == 1)

#Subset race and ethnicity, excluding NH AI/AN results#
filtered_data <- dcis_dat1 %>%
  filter(race_ethnicity_new != 'NH AI/AN')

#Subset age groups dataset excludig NH/AI results#
filtered_data_under <- dcis_dat1_under_65 %>%
  filter(race_ethnicity_new != 'NH AI/AN')
filtered_data_over <- dcis_dat1_over_65 %>%
  filter(race_ethnicity_new != 'NH AI/AN')




##################### Rurality Plots #########################
p1 <- cuminc(Surv(pyt, status_cvd) ~ newrurality_f, data = dcis_dat1) |> 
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
    color = "County level rurality") +
  theme(legend.position = "none")
#> Plotting outcome "1".
#Heart Disease
p2 <- cuminc(Surv(pyt, status_hd) ~ newrurality_f, data = dcis_dat1) |> 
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
    color = "County level rurality") +
  theme(legend.position = "none")
#Cerebrovascular Disease 
p3 <- cuminc(Surv(pyt, status_cbvd) ~ newrurality_f, data = dcis_dat1) |> 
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
    color = "County level rurality") +
  theme(legend.position = "none")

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

((p1 | p2 | p3) +
    plot_annotation(tag_levels = "A")) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold")
  )