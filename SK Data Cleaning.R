# Packages
library(tidyverse)
library(readxl)
library(haven)


d2 <- read_excel("Jan2025-SK-cyberattack survey_US.xlsx") %>% as_factor()
d2 <- d2[-c(1:3), ]  

# Age
d2$birthyr
summary(as.numeric(d2$birthyr))
d2$birthyr <- as.numeric(substr(as.character(d2$birthyr), 1, 4))
d2 <- d2 %>%
  mutate(birthyr = as.numeric(birthyr)) %>%  # make sure it's numeric
  filter(birthyr >= 1943 & birthyr <= 2006)
table(d2$birthyr)
d2$age <- 2025 - as.numeric(d2$birthyr)

summary(d2$age)

#Gender
d2$sex <- as.factor(d2$sex)
table(d2$sex)
summary(d2$sex)
d2 <- d2 %>%
  mutate(sex = recode(sex,
                      "남성" = "Male",
                      "여성" = "Female"))
summary(d2$sex)
# Education
d2$edu <- as.factor(d2$edu)
summary(d2$edu)

d2 <- d2 %>%
  mutate(edu_binary = case_when(
    edu %in% c("고등학교", "국민(초등)학교", "중학교") ~ 0,
    edu %in% c("대학교(4년제)", "대학원", "전문대학(2, 3년제)") ~ 1,
    TRUE ~ NA_real_
  ))

summary(d2$edu_binary)

# Income
d2$income <- d2$Q8...320 %>% as.factor()
summary(d2$income)

# Ideology
d2$ideo <- d2$Q708 %>% as.factor()
summary(d2$ideo)
d2 <- d2 %>%
  mutate(ideo3 = case_when(
    ideo %in% c("다소 보수적", "매우 보수적") ~ "Conservative",
    ideo %in% c("중도") ~ "Moderate",
    ideo %in% c("다소 진보적", "매우 진보적") ~ "Liberal",
    TRUE ~ NA_character_
  )) %>%
  mutate(ideo3 = factor(ideo3, levels = c("Conservative", "Moderate", "Liberal")))
summary(d2$ideo3)



#### Risk Factors ####
### Capable Guardian
# Password
d2$password <- d2$Q2...169 %>% as.factor()
summary(d2$password)
d2 <- d2 %>%
  mutate(password_bin = case_when(
    password %in% c("거의 변경하지 않음", "1년에 최소 1회") ~ 0,
    password %in% c("1주일에 최소 1회", "몇 달에 1회", "몇 주에 1회") ~ 1,
    TRUE ~ NA_real_
  ))
summary(d2$password_bin)

# Anti Virus
d2$anti_virus <- as.factor(d2$Q10...176)
summary(d2$anti_virus)
d2 <- d2 %>%
  mutate(anti_virus_bin = case_when(
    anti_virus == "네" ~ 1,
    anti_virus %in% c("아니오", "잘 모르겠음") ~ 0,
    TRUE ~ NA_real_
  ))

summary(d2$anti_virus_bin)

# two factor
d2$Q14...180

d2$two_factor <- as.factor(d2$Q14...180)
summary(d2$two_factor)
d2 <- d2 %>%
  mutate(two_factor_bin = case_when(
    two_factor == "네" ~ 1,
    two_factor %in% c("아니오", "잘 모르겠음") ~ 0,
    TRUE ~ NA_real_
  ))

summary(d2$two_factor_bin)

### Suitable Target
# Prior IT
d2$prior <- d2$Q9...323 %>% as.factor()
summary(d2$prior)
d2 <- d2 %>%
  mutate(prior = recode(prior,
                        "네" = "Yes",
                        "아니오" = "No"))
summary(d2$prior)


# Internet Use
summary(as.factor(d2$Q1...285))
d2$regularly_internet <- ifelse(d2$Q1...285 %in% c("항상", "자주", "?자주"),
                                "Yes", 
                                "No")
summary(d2$regularly_internet)
# Separate Personal Email
d2$Q14...300
d2$personal_email <- as.factor(d2$Q14...300)
summary(d2$personal_email)
d2 <- d2 %>%
  mutate(personal_email_bin = case_when(
    personal_email == "네" ~ 1,
    personal_email == "아니오" ~ 0,
    TRUE ~ NA_real_
  ))
summary(d2$personal_email_bin)





# Separate Work Email
d2$work_email <- as.factor(d2$Q13...298)
summary(d2$work_email)
d2 <- d2 %>%
  mutate(work_email_bin = case_when(
    work_email == "네" ~ 1,
    work_email == "아니오" ~ 0,
    TRUE ~ NA_real_
  ))
summary(d2$work_email_bin)

# Online Shopping
d2$Q6
d2$online_shopping <- as.factor(d2$Q7...291)
summary(d2$online_shopping)

d2 <- d2 %>%
  mutate(online_shopping_bin = case_when(
    online_shopping %in% c("항상", "1일 1회") ~ 1,
    TRUE ~ 0,
  ))
summary(d2$online_shopping_bin)

# Online Banking
d2$Q5...289

d2$online_banking <- as.factor(d2$Q5...289)
summary(d2$online_banking)
d2 <- d2 %>%
  mutate(online_banking_bin = case_when(
    online_banking %in% c("항상", "1일 1회") ~ 1,
    TRUE ~ 0,
  ))
summary(d2$online_banking_bin)


### Motivated Offender
# Social Media Use
d2$social_media <- as.factor(d2$Q11...296)
summary(d2$social_media)
d2 <- d2 %>%
  mutate(social_media_num = case_when(
    social_media == "NA" ~ 1,  # if "NA" is actually a string
    is.na(social_media) ~ 1,   # if it's a true NA
    social_media == "1달에 여러 번" ~ 2,
    social_media == "1주에 여러 번" ~ 3,
    social_media == "1일 1회" ~ 4,
    social_media == "항상" ~ 5,
    TRUE ~ NA_real_
  ))

summary(d2$social_media_num)

d2 <- d2 %>%
  mutate(social_media = case_when(
    social_media %in% c("항상", "1일 1회") ~ "Often",
    TRUE ~ "Not Often"  # Includes "A few times a month" and NA
  ))

d2$socmedia_often <- d2$social_media %>% as.factor()
summary(d2$socmedia_often)

# Block Follower
d2$block <- as.factor(d2$Q9...175)
summary(d2$block)

d2 <- d2 %>%
  mutate(block_num = case_when(
    block == "아예 안 함"   ~ 1,  # Never
    block == "거의 안 함"   ~ 2,  # Rarely
    block == "가끔"         ~ 3,  # Sometimes
    block == "자주"         ~ 4,  # Often
    block == "항상"         ~ 5,  # Always
    TRUE ~ NA_real_
  ))

summary(d2$block_num)


# Gaming
d2$gaming <- d2$Q18 %>% as.factor()
summary(d2$gaming)

d2 <- d2 %>%
  mutate(gaming_bin = case_when(
    gaming == "네" ~ 1,
    gaming == "아니오" ~ 0,
    TRUE ~ NA_real_
  ))

summary(d2$gaming_bin)

#### Dependent Variables ####
# Ransomware
d2$ransom <- d2$ransom_vic %>% as.factor()

d2$ransom <- factor(d2$ransom,
                    levels = c("네", "아니오", "잘 모르겠음"),
                    labels = c("Yes", "No", "No"))

summary(d2$ransom)
# DDoS
d2$ddos <- d2$ddos_vic %>% as.factor()

d2$ddos <- factor(d2$ddos,
                  levels = c("네", "아니오", "잘 모르겠음"),
                  labels = c("Yes", "No", "No"))

summary(d2$ddos)

# Crypto Attack
d2$crypto_attack <- d2$'?crypto_vic' %>% as.factor()
d2$crypto_attack <- factor(d2$crypto_attack,
                           levels = c("네", "아니오", "잘 모르겠음"),
                           labels = c("Yes", "No", "No"))
summary(d2$crypto_attack)


# Crypto Fraud
d2$crypto_fraud <- d2$Q693 %>% as.factor()
d2$crypto_fraud <- factor(d2$crypto_fraud,
                          levels = c("네", "아니오", "잘 모르겠음"),
                          labels = c("Yes", "No", "No"))

summary(d2$crypto_fraud)
