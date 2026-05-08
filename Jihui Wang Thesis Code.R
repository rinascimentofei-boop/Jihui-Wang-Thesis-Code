# ---------------------------------------
#  Download data from MONA
#  =======================
#  V1: One table       
# ---------------------------------------

# (1) Load packages
# -----------------------------------
library(RODBC)
library(ggplot2)
library(tidyverse)
library(dplyr)
library(purrr)
library(modelsummary)
library(knitr)
library(grf)
library(tidyr)
library(kableExtra)
# (2) Close all connections
# -----------------------------------
odbcCloseAll()


# (3) Set up connection to Database
# -----------------------------------
myconn <- odbcDriverConnect(connection = paste('driver={ODBC Driver 17 for SQL Server}',
                                               'server=MONASQL',
                                               'database=P0515_IFFS_Segregeringens_dynamik',
                                               'trusted_connection=yes', sep=';'))


#------------------------------ Table for LISA 2013-2015 -----------------------------------------

#**********************Lisa 2015-2017***********************
tb15 <- "LISA2015_Individ"
var.names15 <- c("PersonLopNr", "Lan", "FamIdLopNr",  "Civil","AstSni2007",
                 "ArbSokNov", "SyssStat11","CfarLopNr","LoneInk","Sun2000niva")
dt_lisa15 <- sqlQuery(myconn, paste('select ', paste(var.names15, collapse = ','), 
                                      ' from ', tb15, sep = ''))




tb16 <- "LISA2016_Individ"
var.names16 <-c("PersonLopNr", "Lan", "FamIdLopNr", "Sun2000niva","AstSni2007",
                "Civil","ArbSokNov", "SyssStat11","CfarLopNr","LoneInk")

dt_lisa16 <- sqlQuery(myconn, paste('select ', paste(var.names16, collapse = ','), 
                                    ' from ', tb16, sep = ''))



tb17 <- "LISA2017_Individ"

var.names17 <- c("PersonLopNr", "Lan", "FamIdLopNr","Sun2000niva","AstSni2007",
                 "Civil","ArbSokNov", "SyssStat11","CfarLopNr","LoneInk")
dt_lisa17 <- sqlQuery(myconn, paste('select ', paste(var.names17, collapse = ','), 
                                    ' from ', tb17, sep = ''))



#**********************Hushåll15-17***********************

tbhus15 <- "HushallPerson_2015"

var.nameshus15 <- c("P0515_LopNr_HushallsID_2015", "P0515_Lopnr_PersonNr",
                    "HushallsStorlek","HushallsTyp")
dt_hus15 <- sqlQuery(myconn, paste('select ', paste(var.nameshus15, collapse = ','), 
                                    ' from ', tbhus15, sep = ''))

tbhus16 <- "HushallPerson_2016"
var.nameshus16 <- c("P0515_LopNr_HushallsID_2016", "P0515_Lopnr_PersonNr",
                    "HushallsStorlek","HushallsTyp")
dt_hus16 <- sqlQuery(myconn, paste('select ', paste(var.nameshus16, collapse = ','), 
                                   ' from ', tbhus16, sep = ''))

tbhus17 <- "HushallPerson_2017"
var.nameshus17 <- c("P0515_LopNr_HushallsID_2017", "P0515_Lopnr_PersonNr",
                    "HushallsStorlek","HushallsTyp")
dt_hus17 <- sqlQuery(myconn, paste('select ', paste(var.nameshus17, collapse = ','), 
                                   ' from ', tbhus17, sep = ''))



#**********************Other info*******************************

tbbackgrund <- "Bakgrundsdata"
var.namesbackgrund <- c("PersonLopNr","AteranvPersonNr","LandKod","Kon","FodelseAr")
dt_backgrund <- sqlQuery(myconn, paste('select ', paste(var.namesbackgrund, collapse = ','), 
                                 ' from ', tbbackgrund, sep = '')) %>% 
  mutate(PersonLopNr = as.character(PersonLopNr)) %>% 
  distinct(PersonLopNr, .keep_all = TRUE)

# -----------------------------------
odbcCloseAll()

#********************15 baseline data selection verification**********************

dt_backgrund <- dt_backgrund %>% 
  mutate(PersonLopNr = as.character(PersonLopNr),
         FodelseAr = as.numeric(as.character(FodelseAr)))

lisa15 <- dt_lisa15 %>% 
   mutate(
   PersonLopNr = as.character(PersonLopNr),
   ArbSokNov = as.numeric(as.character(ArbSokNov))
   )
 
dt_hus15 <- dt_hus15 %>% 
  rename(PersonLopNr = P0515_Lopnr_PersonNr) %>% 
  mutate(PersonLopNr = as.character(PersonLopNr))

lisa15_all <- lisa15 %>% 
  inner_join(dt_hus15, by = "PersonLopNr") %>% 
  inner_join(dt_backgrund, by = "PersonLopNr") 

## remove AteranvPersonNr = 1
lisa15_filter <- lisa15_all %>% 
  filter(AteranvPersonNr != 1) 

## select people who is 16-64
lisa15_age <- lisa15_filter %>% 
  mutate(Age = 2015 - FodelseAr) %>% 
filter(Age >= 18 & Age <= 64)
## verify age selection
summary(lisa15_age$Age)


## select person who are unemployed
lisa15_unemploy <- lisa15_age %>% 
  filter(SyssStat11 == 5)
## select person who are employed
lisa15_employ <- lisa15_age %>% 
  filter(SyssStat11 %in% c(1,6,7))
## select person who have coresidents
coresident_ids <- lisa15_age %>% 
  group_by(P0515_LopNr_HushallsID_2015) %>% 
  filter(n() > 1) %>% 
  ungroup() %>% 
  pull(PersonLopNr)
## select umemployed person living with peers
lisa15_unemploy_peers <- lisa15_unemploy %>% 
  filter(PersonLopNr %in% coresident_ids) 

## select employed person living with peers
lisa15_employ_peers <- lisa15_employ %>% 
filter(PersonLopNr %in% coresident_ids)


#********************16-17 reference data selection verification**********************

## combine 2016 LISA and 2016 hushall
lisa16 <- dt_lisa16 %>% 
  mutate(
    PersonLopNr = as.character(PersonLopNr),
    ArbSokNov = as.numeric(as.character(ArbSokNov))
  )

dt_hus16 <- dt_hus16 %>% 
  rename(PersonLopNr = P0515_Lopnr_PersonNr) %>% 
  mutate(PersonLopNr = as.character(PersonLopNr))

lisa16_all <- lisa16 %>% 
  inner_join(dt_hus16, by = "PersonLopNr") %>% 
  inner_join(dt_backgrund, by = "PersonLopNr") 

## combine 2017 LISA and 2017 hushall
lisa17 <- dt_lisa17 %>% 
  mutate(
    PersonLopNr = as.character(PersonLopNr),
    ArbSokNov = as.numeric(as.character(ArbSokNov))
  )

dt_hus17 <- dt_hus17 %>% 
  rename(PersonLopNr = P0515_Lopnr_PersonNr) %>% 
  mutate(PersonLopNr = as.character(PersonLopNr))

lisa17_all <- lisa17 %>% 
  inner_join(dt_hus17, by = "PersonLopNr") %>% 
  inner_join(dt_backgrund, by = "PersonLopNr") 

## Follow-up for 2016 & 2017 unemployed group
id_unemploy15 <- lisa15_unemploy_peers %>% 
  pull(PersonLopNr)
unemploy_followup16 <- lisa16_all %>% 
  filter(PersonLopNr %in% id_unemploy15)
unemploy_followup17 <- lisa17_all %>% 
  filter(PersonLopNr %in% id_unemploy15)
## Follow-up for 2016 & 2017 employed group
id_employ15 <- lisa15_employ_peers %>% 
  pull(PersonLopNr)
employ_followup16 <- lisa16_all %>% 
  filter(PersonLopNr %in% id_employ15)
employ_followup17 <- lisa17_all %>% 
  filter(PersonLopNr %in% id_employ15)
## Tracking whether have a new job in 2016 or 2017
lisa16_status <- lisa16_all %>% 
  select(PersonLopNr, SyssStat11_16 = SyssStat11)
lisa17_status <- lisa17_all %>% 
  select(PersonLopNr, SyssStat11_17 = SyssStat11)
tracking_results <- lisa15_unemploy_peers %>% 
  left_join(lisa16_status, by = "PersonLopNr") %>% 
  mutate(found_job_2016 = ifelse(SyssStat11_16 %in% c(1,6,7),"Yes",
                                 ifelse(is.na(SyssStat11_16),"Missing", "No"))) %>%
  left_join(lisa17_status, by = "PersonLopNr") %>% 
  mutate(found_job_2017 = ifelse(SyssStat11_17 %in% c(1,6,7),"Yes",
                                 ifelse(is.na(SyssStat11_16),"Missing", "No"))) %>% 
  mutate(Final_status = case_when(
    found_job_2016 == "Yes" ~ "Found in 2016",
    found_job_2016 == "No" & found_job_2017 == "Yes" ~ "Found in 2017",
    found_job_2016 == "No" & found_job_2017 == "No" ~ "Still Unemployed",
    found_job_2016 == "Missing" & found_job_2017 == "Missing" ~ "Dead/Emigrated",
    TRUE ~ "Lost/Other"
  ))
summary_table <- table(tracking_results$Final_status)
print(summary_table)
## Try to OLS model
kids_stats <- lisa15_all %>% 
  filter(!is.na(P0515_LopNr_HushallsID_2015)) %>% 
  mutate(
    age = 2015 - FodelseAr,
    is_kid_u18 = if_else(age < 18, 1,0)) %>% 
  group_by(P0515_LopNr_HushallsID_2015) %>%
  summarise(
    sum_kids_u18 = sum(is_kid_u18, na.rm = TRUE)
  ) %>% 
  ungroup()
lisa15_prep <- lisa15_age %>% 
  mutate(is_employed = ifelse(SyssStat11 %in% c(1,6,7),1,0)) 
household_emp_stats <- lisa15_prep %>% 
  filter(!is.na(P0515_LopNr_HushallsID_2015)) %>% 
  group_by(P0515_LopNr_HushallsID_2015) %>% 
  summarise(
    ##Employed Peers number
    hh_total_employed = sum(is_employed, na.rm = TRUE),
    ##Unemployed Peers number
    hh_total_unemployed = sum(SyssStat11 == 5, na.rm = TRUE),
    hh_employed_income = sum(ifelse(SyssStat11 %in% c(1,6,7),LoneInk, 0), na.rm = TRUE),
    hh_size = n()
  ) %>% 
  filter(hh_size >= 1) %>% 
  left_join(kids_stats, by = "P0515_LopNr_HushallsID_2015") %>% 
  mutate(
    sum_kids_u18 = if_else(is.na(sum_kids_u18), 0, sum_kids_u18) 
  ) %>% 
  ungroup()
regression_data <- tracking_results %>% 
  left_join(household_emp_stats, by = "P0515_LopNr_HushallsID_2015") %>% 
  filter(Sun2000niva != 999) %>% 
  mutate(
    reemployed_short = if_else(Final_status == "Found in 2016", 1,0),
    reemployed_long = if_else(Final_status == "Found in 2017", 1,0),
    still_not = if_else(Final_status == "Still Unemployed" , 1,0),
    Gender = if_else(Kon == 1, "Male","Female"),
    Migration_Status = case_when(
      LandKod == 1 ~ "Swedish-born",
      LandKod != 1 ~ "Immigrant",
      TRUE ~ "Unknown"),
## Since the sample consists only of individuals unemployed in 2015,
## the respondent's own "is_employed" is 0.
## Therefore, "hh_total:employed" effectively represents the number of 
## employed co-residents
    num_employed_peers =  hh_total_employed,
## unemployed co-residents
    num_unemployed_peers = hh_total_unemployed - 1,
    num_unemployed_peers = if_else(num_unemployed_peers < 0, 0, hh_total_unemployed),
##Similarly, since the respondent has zero income in 2015,
## "hh_total_income" equals the total income of all other household members.
    peer_income = hh_employed_income,
    high_edu = if_else(Sun2000niva >= 400, 1, 0),
    Hushalls_Typ = if_else(sum_kids_u18 > 0, "With Kids under 18", "No Kids")
  )
## Description table
dt <- regression_data %>% 
  filter(Migration_Status != "Unknown",
         !is.na(num_employed_peers),!is.na(num_unemployed_peers), 
         !is.na(peer_income),!is.na(Age),!is.na(Gender),!is.na(Hushalls_Typ),
         !is.na(high_edu),!Final_status %in% c("Dead/Emigrated","Lost/Other")) %>% 
  mutate(
    Peer_group = if_else(num_employed_peers >= 1,
                         "Has employed peers N= 351,647",
                         "No employed peers N= 24,312"),
    Female = if_else( Gender == "Female", 1,0),
         Male = if_else( Gender == "Male", 1,0),
         Have_children = if_else(Hushalls_Typ == "With Kids under 18",1,0),
         No_Kids = if_else(Hushalls_Typ == "No Kids", 1,0),
    Immigrant = if_else(Migration_Status == "Immigrant", 1, 0),
    Swedish_born =if_else(Migration_Status == "Swedish-born", 1, 0) ) %>% 
  select(
    Reemployed_16 = reemployed_short,
    Reemployed_17 = reemployed_long,
    Peer_count = num_employed_peers,
    Still_unemployed = still_not,
    Peer_income = peer_income, 
  Age = Age,
  Female,
  Male,
  Have_children,
  No_Kids,
  High_education = high_edu,
  Immigrant,
  Swedish_born,
  Peer_group
) 
table(dt$Reemployed_16)
table(dt$Reemployed_17)
table(dt$Still_unemployed)

table(dt$Peer_group)
datasummary(Reemployed_16 + Reemployed_17 +
              Still_unemployed + Peer_count +
              Peer_income + Age + Female + Male 
            + Immigrant + Swedish_born + Have_children
             + No_Kids + High_education   ~ Peer_group * 
              (Mean + SD + Min + Max),
             dt, fmt = 2,
            title = "Table 1. Descriptive Statistics by Employed Co-residents Status")
## OLS model 1: the influence of coresident on reemployment
p33 <- quantile(dt$Peer_income,0.33, na.rm = TRUE)
p66 <- quantile(dt$Peer_income,0.66, na.rm = TRUE)
dt_ols <- dt %>% 
  mutate(
    Has_peers = factor(if_else(Peer_count > 0,1,0), levels = c(0,1)),
    Peer_count_cat = case_when(
      Peer_count == 0 ~ "0_Peers",
      Peer_count == 1 ~ "1_Peers",
      Peer_count >= 2 ~ "2_Peers"
    ),
    Peer_income_level = ifelse(Peer_count == 0, "No_Peer",
                        ifelse(Peer_income <= p33, "Low_Income",
                         ifelse(Peer_income <= p66,"Medium_Income","High_Income"))),
    Peer_income_level = factor(Peer_income_level,
                               levels = c("Low_Income","No_Peer", "Medium_Income", "High_Income")),
    Peer_count_cat = factor(Peer_count_cat, 
                            levels = c("0_Peers","1_Peers","2_Peers")),
    Reemployed = pmax(Reemployed_16 ,Reemployed_17),
    Age_sq = Age^2 
  )
model_ols_1 <- lm(Reemployed ~ Has_peers + Age + Age_sq + Female + Have_children  
                   + High_education + Immigrant,
                  data = dt_ols)
model_ols_2 <- lm(Reemployed ~  Peer_income_level + Age + Age_sq + Female + Have_children  
                  + High_education + Immigrant,
                  data = dt_ols)
model_ols_3 <- lm(Reemployed ~ Peer_count_cat  + Age + Age_sq + Female + Have_children  
                  + High_education + Immigrant,
                  data = dt_ols)
cm <- c(
  "(Intercept)" = "(Intercept)",
  "Has_peers1" = "Has peers",
  "Peer_count_cat1_Peers" = "One Peer",
  "Peer_count_cat2_Peers" = "Two or More Peers",
  "Peer_income_levelMedium_Income" = "Medium-Income Peer",
  "Peer_income_levelHigh_Income" = "High-Income Peer",
  "Age" = "Age",
  "Age_sq" = "Age Square",
  "Female" = "Female",
  "Have_children" = "Have Children",
  "High_education" = "High Education",
  "Immigrant" = "Immigrant"
)
modelsummary(list("Model1: Binary" = model_ols_1,
                  "Model2: Income" = model_ols_2,
                  "Model3: Scale" = model_ols_3),
            coef_map = cm,
             stars = TRUE,
            fmt = 4,
            title = "Table 2. OLS Regression on Reemployment Probability",
            notes = list(
              "Note: Standard Error in parentheses. + p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001",
            "Reference groups: 0 Peer, Low Income,Male,No Children, Immigrant"))

table(dt_ols_1$Migration_Status)
table(dt_ols$Peer_count_cat, useNA = "always")
table(dt_ols$Peer_count, useNA = "always")
summary(dt$Peer_income[dt$Peer_count == 0])
table(dt_ols$Has_peers, dt_ols$Peer_income_level)
summary(model_ols_1)$coefficients["Age_sq", ]
## Subgroup Heterogeneity Analysis Table
 dt_heter  <- dt_ols  %>% 
  mutate(
    Y_short = Reemployed_16,
    Y_long = pmax(Reemployed_16, Reemployed_17),
    Peer_income_level_rf = cut(Peer_income,
                          breaks = quantile(Peer_income, probs = seq(0, 1, 1/3),na.rm = TRUE),
                            labels = c("Low_Income", "Medium_Income", "High_Income"),
                            include.lowest = TRUE),
    Reemployed = pmax(Reemployed_16 ,Reemployed_17),
    Migration = case_when( 
      Migration ==  "Immigrant(N=92,058)" ~ "Immigrant",
      Migration == "Swedish-born(N=288,361)" ~ "Swedish-born",
      TRUE ~ Migration    ),
    Immigrant = if_else(Migration == "Immigrant", 1,0))

## Casual Forest for short run and long run
df_rf_heter <- dt_heter %>% 
  filter(!is.na(Y_short),!is.na(Y_long),!is.na(Peer_income)) %>% 
##  filter(Peer_income > 0) %>% 
  filter(Peer_count > 0) %>% 
  mutate(
    Peer_zero_income = as.numeric(Peer_income == 0),
    log_peer_income = ifelse(Peer_income > 0, log(Peer_income), NA)
    )%>% 
  select(Y_short,Y_long, Peer_income, Age, Female, Have_children,
         High_education, Immigrant, Migration, log_peer_income, Peer_zero_income,
         Peer_income_level_rf)
X <- model.matrix(~ Age + Female + Have_children + High_education + Immigrant
                  + Peer_zero_income,
                  data = df_rf_heter)[, -1]
W <- ifelse(is.na(as.numeric(df_rf_heter$log_peer_income)), 0, as.numeric(df_rf_heter$log_peer_income))
set.seed(1234)
cforest_short <- causal_forest(  X = X,
                                 Y = as.numeric(df_rf_heter$Y_short),
                                 W = W,
                                 num.trees = 500)
df_rf_heter$cate_short <- predict(cforest_short)$predictions
cforest_long <- causal_forest(  X = X,
                                 Y = as.numeric(df_rf_heter$Y_long),
                                 W = W,
                                 num.trees = 500)
df_rf_heter$cate_long <- predict(cforest_long)$predictions

## Create sequence of log_peer_income (from min to max)
income_seq <- seq(
  min(df_rf_heter$log_peer_income, na.rm = TRUE),
  max(df_rf_heter$log_peer_income, na.rm = TRUE),
  length.out = 50
)

##Calculate the average CATE for each bin
pred_short <- predict(cforest_short, estimate.variance = TRUE)
pred_long <- predict(cforest_long, estimate.variance = TRUE)
df_rf_heter$cate_short <- predict(cforest_short)$predictions
df_rf_heter$cate_long <- predict(cforest_long)$predictions
df_rf_heter$var_short <- pred_short$variance.estimates
df_rf_heter$var_long <- pred_long$variance.estimates
## Calculate the average CATE for each income value
df_pdp <- df_rf_heter %>% 
  mutate(
    income_bin = cut(log_peer_income,
                     breaks = quantile(log_peer_income,
                                       probs = seq(0, 1, 0.1),
                                       na.rm = TRUE),
                     include.lowest = TRUE,
                     labels = FALSE),
    income_midpoint = cut(log_peer_income,
                          breaks = quantile(log_peer_income,
                                            probs = seq(0, 1, 0.1),
                                            na.rm = TRUE),
                          include.lowest = TRUE)
  )
pdp_binned <- df_pdp %>% 
  group_by(income_bin) %>% 
  summarise(
    mean_log_income = mean(log_peer_income, na.rm = TRUE),
    mean_cate_short = mean(cate_short),
    mean_cate_long = mean(cate_long),
    se_short = sqrt(mean(var_short)) / n(),
    se_long = sqrt(mean(var_long)) / n(),
    n = n(),
    .groups = "drop"
  ) %>% 
  filter(!is.na(income_bin))
## Calculate Subgroup Descriptive table
get_desc_stats <- function(df, group_var, level_labels = NULL){
  df %>% 
    group_by(across(all_of(group_var))) %>% 
    summarise(
      N = n(),
      Reemployed_16_pct = round(mean(Y_short == 1, na.rm = TRUE) * 100, 1),
      Not_Reemployed_16_pct = round(mean(Y_short == 0, na.rm = TRUE) *100, 1),
      Reemployed_17_pct = round(mean(Y_long == 1, na.rm = TRUE) * 100, 1),
      Not_Reemployed_17_pct = round(mean(Y_long == 0, na.rm = TRUE) *100, 1),
      .groups = "drop"
    ) %>% 
    rename(Level = all_of(group_var)) %>% 
    mutate(Level = as.character(Level))
}

# Subgroup
gender_stats <- get_desc_stats(df_rf_heter, "Female") %>% 
  mutate(Level = ifelse(Level == "1", "Female", "Male"))

migration_stats <- get_desc_stats(df_rf_heter, "Migration")

children_stats <- get_desc_stats(df_rf_heter,"Have_children") %>% 
  mutate(Level = ifelse(Level == "1", "Have Children", "No Children"))

education_stats <- get_desc_stats(df_rf_heter,"High_education") %>% 
  mutate(Level = ifelse(Level == "1", "High Education", "Low/Medium Education"))

## Zero Peer Income vs Has Peer Income
peer_income_stats <- df_rf_heter %>% 
  mutate(Peer_income_group = ifelse(Peer_income == 0, "Zero Income Peer", "Positive Income Peer")) %>% 
  get_desc_stats("Peer_income_group")

## Total
total_stats <- df_rf_heter %>% 
  summarise(
    N = n(),
    Reemployed_16_pct = round(mean(Y_short == 1, na.rm = TRUE) * 100, 1),
    Not_Reemployed_16_pct = round(mean(Y_short == 0, na.rm = TRUE) *100, 1),
    Reemployed_17_pct = round(mean(Y_long == 1, na.rm = TRUE) * 100, 1),
    Not_Reemployed_17_pct = round(mean(Y_long == 0, na.rm = TRUE) *100, 1)
  ) %>% 
  mutate(Level = "Total")

#Combine subgroup
desc_table <- bind_rows(
  gender_stats,
  migration_stats,
  children_stats,
  education_stats,
  peer_income_stats,
  total_stats
) %>% 
  select(Level, N,
         Reemployed_16_pct,  Not_Reemployed_16_pct,
         Reemployed_17_pct,  Not_Reemployed_17_pct
  )
#Generate Kable Table
desc_table %>% 
  kable(
    caption = "Table 2. Causal Forest Descriptive Statistics by Subgroup",
    col.names = c("Subgroup", "N",
                  "Reemployed(%)", "Not Reemployed(%)",
                  "Reemployed(%)", "Not Reemployed(%)"),
    align = "lrrrrr",
    booktabs = TRUE
  ) %>% 
  kable_classic(full_width = FALSE, html_font = "Time New Roman") %>% 
  kable_styling(full_width = FALSE, font_size = 12) %>% 
  add_header_above(c(" " = 2,
                     "Short-run(2016)" = 2,
                     "Long-run(2017)" = 2)) %>% 
  pack_rows("By Gender", 1, 2) %>% 
  pack_rows("By Migration Status", 3, 4) %>% 
  pack_rows("By Parental Status", 5, 6) %>%
  pack_rows("By Education Level", 7, 8) %>%
  pack_rows("By Peer Income", 9, 10) %>%
  pack_rows("Total", 11, 11) %>% 
  footnote(
    general = "Percentages are calculted within each subgroup based on the Causal Forest sample. Sample is restricted to individuals with at least one co-resident(Peer_count > 0)",
    footnote_as_chunk = TRUE,
    escape = FALSE
  )

## Figure 1.
ate_short <- average_treatment_effect(cforest_short,
                                      subset = !is.na(df_rf_heter$log_peer_income))
ate_long <- average_treatment_effect(cforest_long,
                                     subset = !is.na(df_rf_heter$log_peer_income))
pdp_long <- pdp_binned %>% 
  pivot_longer(
    cols = c(mean_cate_short,mean_cate_long),
    names_to = "Run",
    values_to = "CATE"
  ) %>% 
  mutate(
    SE = ifelse(Run == "mean_cate_short", se_short, se_long),
    Run = ifelse(Run == "mean_cate_short",
                 "Short-run(2016)", "Long-run(2017)"),
    lower = CATE - 1.96 * SE,
    upper = CATE + 1.96 * SE
  )
pdp_long$Run <- factor(pdp_long$Run,
                       levels = c("Short-run(2016)", "Long-run(2017)"))
Zero_bin <- df_pdp %>%
  filter(is.na(log_peer_income)) %>% 
  summarise(
    income_bin = 0,
    mean_log_income = NA_real_,
    mean_cate_short = mean(cate_short, na.rm = TRUE),
    mean_cate_long = mean(cate_long, na.rm = TRUE),
    se_short = sqrt(mean(var_short, na.rm = TRUE)) / n(),
    se_long = sqrt(mean(var_long, na.rm = TRUE)) / n(),
    n = n(),
    .groups = "drop"
  ) %>% 
  pivot_longer(
    cols = c(mean_cate_short, mean_cate_long),
    names_to = "Run",
    values_to = "CATE"
  ) %>% 
  mutate(
    SE = ifelse(Run == "mean_cate_short", se_short, se_long),
    Run = ifelse(Run == "mean_cate_short", "Short-run(2016)","Long-run(2017)"),
    lower = CATE - 1.96 * SE,
    upper = CATE + 1.96 * SE,
    mean_log_income = -1
  )
pdp_long_full <- bind_rows(Zero_bin, pdp_long)
pdp_long_full$Run <- factor(pdp_long_full$Run,
                        levels = c("Short-run(2016)", "Long-run(2017)"))

#Plot
ggplot(pdp_long_full, aes(x = mean_log_income, y = CATE, color = Run)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.8) +
  geom_hline(yintercept = unname(ate_short["estimate"]), linetype = "dotted", color = "#4C72B0", linewidth = 0.8) +
  geom_hline(yintercept = unname(ate_long["estimate"]), linetype = "dotted", color = "#DD8452", linewidth = 0.8) +
  annotate(
    "text",
    x = max(pdp_long_full$mean_log_income, na.rm = TRUE),
    y = unname(ate_short["estimate"]),
    label = paste0("ATE= ",
                   formatC(ate_short["estimate"], format = "f", digits = 4),
                   "(SE = ",
                   formatC(ate_short["std.err"], format = "f", digits = 4),")"),
    hjust = 1.6, vjust = -0.6,
    size = 3, color = "#4C72B0") +
  annotate(
    "text",
    x = max(pdp_long_full$mean_log_income, na.rm = TRUE),
    y = unname(ate_long["estimate"]),
    label = paste0("ATE= ",
                   formatC(ate_long["estimate"], format = "f", digits = 4),
                   "(SE = ",
                   formatC(ate_long["std.err"], format = "f", digits = 4),")"),
    hjust = 1.6, vjust = 1.6,
    size = 3, color = "#DD8452") +

  scale_color_manual(values = c("Short-run(2016)" = "#4C72B0",
                                "Long-run(2017)" = "#DD8452")) +
  scale_x_continuous(
    breaks = c(-1, log(c(500, 1000, 2000, 5000,20000))),
    labels = c("Zero Income","0.5K","1K","2k","5K","20K"),
    limits = c(-1, log(20000)),
    expand = c(0.02, 0)
  ) +
  labs(
    title = "Figure1: Marginal Effect of Peer Income On Reemployment Probability",
    subtitle = "Dotted lines indicate overall ATE; Short-run reflects H1, Long-run reflects H2",
    x = "Peer Income(SEK, log scale)",
    y = "Conditional Average Treatment Effect (CATE)",
    color = NULL, 
    caption = "Note: All estimates statistically signficant at p < 0.001. Confidence intervals omitted due to negligible width.(N = 370,000+)"
  ) + 
  theme_bw(base_size = 13) +
    theme(legend.position = "top",
          plot.caption = element_text(hjust = 0, color = "gray40", size = 9))

## Make heterogeneity analysis
get_group_ate <- function(forest, subset_idx){
  if(sum(subset_idx) < 10) {return(c(estimate = NA, se = NA))
  }
  valid_idx <- subset_idx & (forest$W.orig > 0)
  if(sum(valid_idx) < 10){return(c(estimate = NA))}
tryCatch({
  ate_result <- average_treatment_effect(forest, subset = valid_idx)
  c(estimate = unname(ate_result[1]),se = unname(ate_result[2]))
  }, error = function(e){
    c(estimate = NA_real_, se = NA_real_)
  })  
} 

get_subgroup_stats <- function(df, forest_short, forest_long, group_var){
  levels_of_group <- unique(df[[group_var]])
  levels_of_group <- levels_of_group[!is.na(levels_of_group)]
  results <- lapply(levels_of_group, function(lvl) {
    subset_idx <- df[[group_var]] == lvl
    
    sr <- get_group_ate(forest_short, subset_idx)
    lg <- get_group_ate(forest_long, subset_idx)
    
    data.frame(
      Group = group_var,
      Level = as.character(lvl),
      SR_Mean = unname(sr["estimate"]),
      SR_SE = unname(sr["se"]),
      LG_Mean = unname(lg["estimate"]),
      LG_SE = unname(lg["se"]),
      N = sum(subset_idx),
      stringsAsFactors = FALSE
    )
  })
  bind_rows(results)
}
##df_rf_heter %>% count(Migration)
##df_rf_heter %>% count(Female)
##df_rf_heter %>% count(Have_children)
##df_rf_heter %>% count(High_education)
class(df_rf_heter)
valid_idx <- df[["Female"]] == 1

table_heterogeneity <- 
  bind_rows(
    get_subgroup_stats(df_rf_heter,cforest_short,cforest_long,"Migration"),
    get_subgroup_stats(df_rf_heter,cforest_short,cforest_long,"Female"),
    get_subgroup_stats(df_rf_heter,cforest_short,cforest_long,"Have_children"),
    get_subgroup_stats(df_rf_heter,cforest_short,cforest_long,"High_education")
  )

## Kable table
add_stars <- function(val,se){
  if(is.na(val)|| is.na(se) || se == 0) return(sprintf("%.4f",val))
  t_stat <- abs(val / se)
  stars <- ""
  if(t_stat > 3.29) starts <- "***"
  else if(t_stat > 2.58) starts <-"**"
  else if(t_stat > 1.96) starts <- "*"
  sprintf("%.4f%s (%.4f)",val, stars, se)
}
table_to_print <- table_heterogeneity %>% 
  mutate(
    SR_t = abs(SR_Mean / SR_SE),
    SR_stars = case_when(
      SR_t > 3.29 ~ "***",
      SR_t > 2.58 ~ "**",
      SR_t > 1.96 ~ "*",
      TRUE ~ ""
    ),
    SR_Display = paste0(formatC(SR_Mean, format = "f", digits = 4),
                        SR_stars,
                        "(",
                        formatC(SR_SE, format = "f", digits = 4),
                        ")"),
    LG_t = abs(LG_Mean / LG_SE),
    LG_stars = case_when(
      LG_t > 3.29 ~ "***",
      LG_t > 2.58 ~ "**",
      LG_t > 1.96 ~ "*",
      TRUE ~ ""
    ),
    LG_Display = paste0(formatC(LG_Mean, format = "f", digits = 4),
                        LG_stars,
                        "(",
                        formatC(LG_SE, format = "f", digits = 4),
                        ")"),
    Level_Label = case_when(Group == "Migration" ~ as.character(Level),
    Group == "Female" & Level == "0" ~ "Male",
    Group == "Female" & Level == "1" ~ "Female",
    Group == "Have_children" & Level == "0" ~ "No Children",
    Group == "Have_children" & Level == "1" ~ "Have Children",
    Group == "High_education" & Level == "0" ~ "Low/Medium Education",
    Group == "High_education" & Level == "1" ~ "High Education",
    TRUE ~ as.character(Level)
                           )
  ) %>% 
  select(Level_Label,SR_Display,LG_Display)
table_to_print %>% 
  kable(caption = "Table 3. Heterogeneous Treatment Effects of Peer Income(Causal Forest Anlysis)",
        col.names = c("Subgroup","Short-run(2016)", "Long-run(2017)"),
        align = "lrr",
        booktabs = TRUE
  ) %>% 
  kable_classic(full_width = F,
                html_font = "Times New Roman") %>% 
  pack_rows("By Migration Status",1,2) %>% 
  pack_rows("By Gender",3,4) %>%
  pack_rows("By Parental Status",5,6) %>% 
  pack_rows("By Education Level",7,8) %>% 
  footnote(general = "Notes:***p < 0,001. The Mean Effect represents the change 
           in reemployment probability per unit increase in peer income.
           Standard errors in parentheses.",
           footnote_as_chunk = TRUE)
