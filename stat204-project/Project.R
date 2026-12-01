# 0. data preprocessing

#rm(list= ls())
getwd()
#setwd("/Users/hanjunko/UCSC/Class/26-3 204 Stat Data Analysis/STAT204_Project")
#install.packages('here')
library(here)
library(tidyverse)
library(dplyr)
library(ggplot2)

njpa <- read.table(here('data','public.dat'))

#njpa <- read.table('public.dat')
head(njpa)
ncol(njpa)
colnames(njpa) <-c(
  'sheet','chain','co_owned','state','southj','centralj','northj','pa1','pa2','shore',	
  'ncalls',	'empft','emppt','nmgrs','wage_st','inctime','firstinc','bonus','pctaff',	
  'meals','open','hrsopen','psoda','pfry','pentree','nregs','nregs11','type2','status2',
  'date2','ncalls2','empft2','emppt2','nmgrs2','wage_st2','inctime2','firstin2','special2',
  'meals2','open2r',	'hrsopen2',	'psoda2',	'pfry2',	'pentree2',	'nregs2',	'nregs112')


# change chr to numeric
numeric_vars <- c(
  "empft", "emppt", "nmgrs", "wage_st",
  "inctime", "firstinc", "pctaff",
  "psoda", "pfry", "pentree", "nregs", "nregs11",
  "ncalls2", "empft2", "emppt2", "nmgrs2", "wage_st2",
  "inctime2", "firstin2", "special2", "meals2",
  "open2r", "hrsopen2", "psoda2", "pfry2", "pentree2",
  "nregs2", "nregs112"
)
njpa <- njpa %>%
  mutate(across(all_of(numeric_vars), as.numeric))



# factor
njpa <- njpa %>%
  mutate(
    chain = factor(chain),

    co_owned = factor(co_owned),
    state = factor(state),

    southj = factor(southj),
    centralj = factor(centralj),
    northj = factor(northj),
    pa1 = factor(pa1),
    pa2 = factor(pa2),
    shore = factor(shore),

    bonus = factor(bonus),
    meals = factor(meals),
    type2 = factor(type2),
    status2 = factor(status2),
    special2 = factor(special2),
    meals2 = factor(meals2)
  )

summary(njpa)



#. reproduction

njpa <- njpa %>%
  mutate(
    fte  = empft + 0.5 * emppt + nmgrs,
    fte2 = empft2 + 0.5 * emppt2 + nmgrs2
  ) %>%
  filter(
    !is.na(fte),
    !is.na(fte2)
  )



njpa_long <- njpa %>%
  select(sheet, state, fte, fte2) %>%
  pivot_longer(
    cols = c(fte, fte2),
    names_to = "period",
    values_to = "employment"
  ) %>%
  mutate(
    post = ifelse(period == "fte2",1,0)
  )
head(njpa_long)

model0 <- lm(
  employment ~ state * post,
  data = njpa_long
)
summary(model0)
## state1:post    2.750
## p-value : 0.1126


employment_summary <- njpa %>%
  group_by(state) %>%
  summarise(
    mean_before = mean(fte, na.rm = TRUE),
    mean_after = mean(fte2, na.rm = TRUE),

    change = mean_after - mean_before,
    number = n(),
    .groups = "drop"
  )

employment_summary

nj_change <- employment_summary %>%
  filter(state == 1) %>%
  pull(change)

pa_change <- employment_summary %>%
  filter(state == 0) %>%
  pull(change)
nj_change - pa_change # 2.75



# 1. 

## ftshare = empft/(empfy + emppt)

njpa <- njpa %>%
  mutate(
    FTShare1 = empft / (empft + emppt),
    FTShare2 = empft2 / (empft2 + emppt2),
    Change_FTShare = FTShare2 - FTShare1
  )

njpa$Change_FTShare

njpa <- njpa %>%
  filter(
    !is.na(FTShare1),
    !is.na(FTShare2),
    !is.na(pctaff),
    !is.na(state),
    !is.na(chain),
    !is.na(co_owned),
    status2 == 1
  )

nrow(njpa) # 345

model1 <- lm(
  Change_FTShare ~ pctaff + state + chain + co_owned,
  data = njpa
)
summary(model1)

#png("/Users/hanjunko/UCSC/Class/26-3 204 Stat Data Analysis/stat204-project/photos/Diagnosis.png",
#    width = 2400,
#    height = 1200,
#    res = 300)
par(mfrow = c(1,2))
plot(model1, which = 1) # linearity, constant variance O
plot(model1, which = 2) # normality O
par(mfrow = c(1,1))

#dev.off()


####################################
# 2.

# Convert the dataset into long format



njpa2_long <- njpa %>%
  select(
    sheet,
    state,
    nmgrs,
    nmgrs2
  ) %>%
  pivot_longer(
    cols = c(nmgrs, nmgrs2),
    names_to = "period",
    values_to = "managers"
  ) %>%
  mutate(
    post = ifelse(period == "nmgrs2", 1, 0)
  )

head(njpa2_long)


# manual calculation

group_means <- njpa2_long %>%
  group_by(state, post) %>%
  summarise(
    mean_managers = mean(managers, na.rm = TRUE),
    observations = n(),
    .groups = "drop"
  )
group_means 

NJ_before <- group_means %>%
  filter(state == 1, post == 0) %>%
  pull(mean_managers)

NJ_after <- group_means %>%
  filter(state == 1, post == 1) %>%
  pull(mean_managers)

PA_before <- group_means %>%
  filter(state == 0, post == 0) %>%
  pull(mean_managers)

PA_after <- group_means %>%
  filter(state == 0, post == 1) %>%
  pull(mean_managers)

did_manual <- (NJ_after - NJ_before) - (PA_after - PA_before)
did_manual # -0.008852665

# Difference-in-Differences regression
model2 <- lm(managers ~ state * post, data = njpa2_long)
summary(model2)

model2$coefficients[[4]] # -0.008852665, identical to manual calculation
# p-value of state1:post is 0.965, insiginicant, 
# suggesting that New Jersey's minimum-wage increase did not have a detectable effect 
# on managerial employment relative to Pennsylvania during the study period.


# diagnostic: parallel trends
group_means2 <- njpa2_long %>%
  group_by(state, post) %>%
  summarise(
    mean_employment = mean(managers, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    state = ifelse(state == 1, "NJ", "PA")
    #,    period = ifelse(post == 1, "2nd", "1st")
  )

# Plot the group means
ggplot(group_means2,
       aes(x = as.numeric(post), y = mean_employment,
           color = state, group = state)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) + 
  #scale_x_discrete(breaks = c("0", "1"),labels = c("1st", "2nd"))
  scale_x_continuous(breaks = c(0, 1),labels = c("1st", "2nd")) +
  labs(
    title = "Managerial Employment Trends: New Jersey vs Pennsylvania",
    x = "Interview Period",
    y = "Average Managerial Employment",
    color = "State"
  ) +
  theme_minimal()


#########
# 3. triple DiD

njpa <- njpa %>%
  mutate(
    emp_pre = empft + 0.5 * emppt + nmgrs,
    emp_post = empft2 + 0.5 * emppt2 + nmgrs2
  ) %>%
  filter(
    !is.na(empft),
    !is.na(empft2),
    !is.na(emppt),
    !is.na(emppt2),
    !is.na(nmgrs), 
    !is.na(nmgrs2)
  )

njpa3_long <- njpa %>%
  select(sheet, state, co_owned, emp_pre, emp_post) %>%
  pivot_longer(
    cols = c(emp_pre, emp_post),
    names_to = "post",
    values_to = "employment"
  ) %>%
  rename(
    company = co_owned
  ) %>%
  mutate(
    post = as.integer(post == "emp_post"),
  )


model3 <- lm(
  employment ~ state * post * company,
  data = njpa3_long
)
summary(model3)
model3$coefficients['state1:post:company1'] # -0.3434
# p-value 0.926240. Accept Null: beta_7 = 0.
# no difference btw company-owned and franchised.


# diagnosis: parallel trends

group_means3 <- njpa3_long %>%
  group_by(state, post, company) %>%
  summarise(
    mean_employment = mean(employment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    state = ifelse(state == 1, "NJ", "PA"),
    period = ifelse(post == 1, "2nd", "1st"),
    company = ifelse(company == 1, "Company-owned", "Franchised") # ownership
  )
group_means3

ggplot(
  group_means3,
  aes(
    x = post, y = mean_employment,
    color = state, group = state
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~ company) + # divide the plot by company column
  scale_x_continuous(breaks = c(0, 1),labels = c("1st", "2nd")) +
  labs(
    title = "Employment Trends by Ownership Type",
    subtitle = "New Jersey vs Pennsylvania",
    x = "Interview Period",
    y = "Average Employment",
    color = "State"
  ) +
  theme_minimal()


### check 'renv', 'lintr' package for reproducibility
### I may need readme.md and agents.md file -> check !!!!!!!!!!!!!!!!!!!!!!!!!!!
## Read lecture note Week9 once again to check what kind of file I need.

fs::dir_tree(recurse = 2)

install.packages("renv")
library(renv)

init()
