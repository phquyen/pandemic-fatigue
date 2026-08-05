load("Covid_data_prepared.RData")

# -------- MODELS 
## ------- BASE MODEL: compliance ~ group
## Separate first to check the confounding
m_age <- lm(i12_health_6 ~ age_group, data = df_yougov)
summary(m_age)
Anova(m_age)
  # avg compliance of group 45-60+ lower compliance than baseline (18-30), 30-45 not too much different 

m_gender <- lm(i12_health_6 ~ gender, data = df_yougov)
summary(m_gender)
Anova(m_gender)
  # male's compliance less than female but not too much different

m_emp <- lm(i12_health_6 ~ employment_group, data = df_yougov)
summary(m_emp)
Anova(m_emp)
  # new point: not working group comp higher than full-time (base)
  # retired/ part time: lower 
  # retired and over 60: both comp very low -> check again to confirm its independent var or not

m_combine <- lm(i12_health_6 ~ age_group + employment_group + gender, data = df_yougov)
summary(m_combine)
Anova(m_combine)

## -------- PHASE MODEL 
df_yougov_with_stringency$phase <- factor(
  ifelse(df_yougov_with_stringency$qweek <= 30, "phase-1",
         ifelse(df_yougov_with_stringency$qweek <= 40, "phase-2", "phase-3")),
  levels = c("phase-1", "phase-2", "phase-3")
)

table(df_yougov_with_stringency$phase) # number of individual responses 
  # phase-1       phase-2       phase-3 
  # 29937 (55%)   10013 (19%)   13883 (26%)
## age
m_phase_age <- lm(i12_health_6 ~ phase * age_group,
              data = df_yougov_with_stringency)
summary(m_phase_age)
Anova(m_phase_age)

## gender 
m_phase_gender <- lm(i12_health_6 ~ phase * gender,
                  data = df_yougov_with_stringency)
summary(m_phase_gender)
Anova(m_phase_gender)

## emp status 
m_phase_emp <- lm(i12_health_6 ~ phase * employment_group,
                     data = df_yougov_with_stringency)
summary(m_phase_emp)
Anova(m_phase_emp)

# combine model 
m_phase_combine <- lm(
  i12_health_6 ~ phase * age_group + phase * (gender + employment_group),
  data = df_yougov_with_stringency
)
summary(m_phase_combine)
Anova(m_phase_combine)

## -------- NOT WORKING BREAK DOWN 
sub_not_working <- df_yougov_with_stringency[
  df_yougov_with_stringency$employment_group == "Not working", ]

table(sub_not_working$age_group)

m_nw_age <- lm(i12_health_6 ~ phase * age_group, 
               data = sub_not_working)
summary(m_nw_age)


aggregate(i12_health_6 ~ employment_group + age_group, 
          data = df_yougov_with_stringency, 
          FUN = mean, na.rm = TRUE)


sum(is.na(df_yougov$i12_health_6))
