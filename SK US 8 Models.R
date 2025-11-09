library(lmtest)
library(sandwich)

# Descriptive Statistics
summary(as.factor(d$ransomware))
summary(as.factor(d2$ransomware))

summary(as.factor(d$ddos))
summary(as.factor(d2$ddos))

summary(as.factor(d$crypto_fraud))
summary(as.factor(d2$crypto_fraud))

summary(as.factor(d$crypto_attack))
summary(as.factor(d2$crypto_attack))

# Demographic

summary(d$age)
sd(d$age)
summary(d2$age)
sd(d2$age)

summary(as.factor(d$sex))
summary(as.factor(d2$sex))

summary(as.factor(d$edu_binary))
summary(as.factor(d2$edu_binary))

summary(as.factor(d$ideo3))
summary(as.factor(d2$ideo3))

# Key variables password_binary + antivirus + twofactor + 


summary(as.factor(d$password_binary))
summary(as.factor(d2$password_binary))

summary(as.factor(d$antivirus))
summary(as.factor(d2$antivirus))

summary(as.factor(d$twofactor))
summary(as.factor(d2$twofactor))

summary(as.factor(d$priorit))
summary(as.factor(d2$priorit))

summary(as.factor(d$regularly_internet))
summary(as.factor(d2$regularly_internet))

summary(as.factor(d$work_email))
summary(as.factor(d2$work_email))

summary(as.factor(d$personal_email))
summary(as.factor(d2$personal_email))

summary(as.factor(d$online_banking))
summary(as.factor(d2$online_banking))

summary(as.factor(d$online_shopping))
summary(as.factor(d2$online_shopping))

summary(as.factor(d$socmedia_often))
summary(as.factor(d2$socmedia_often))

summary(as.factor(d$block_num))
summary(as.factor(d2$block_num))

d <- d %>%
  mutate(block_cat = case_when(
    block_num == 1 ~ "never",
    block_num %in% c(2, 3) ~ "sometime",
    block_num %in% c(4, 5) ~ "often",
    TRUE ~ NA_character_
  )) %>%
  mutate(block_cat = factor(block_cat, levels = c("never", "sometime", "often")))

summary(d$block_cat)

d2 <- d2 %>%
  mutate(block_cat = case_when(
    block_num == 1 ~ "never",
    block_num %in% c(2, 3) ~ "sometime",
    block_num %in% c(4, 5) ~ "often",
    TRUE ~ NA_character_
  )) %>%
  mutate(block_cat = factor(block_cat, levels = c("never", "sometime", "often")))

summary(d2$block_cat)

summary(as.factor(d$gaming_bin))
summary(as.factor(d2$gaming_bin))

# Recode
d2$twofactor <- d2$two_factor_bin
d2$personal_email <- d2$personal_email_bin
d2$online_banking <- d2$online_banking_bin
d$online_banking <- d$bank_often_binary
summary(d$online_banking)
d$online_shopping <- d$shopping_often
summary(d$online_shopping)
# Ransomware
US_ransomware <- lm(ransomware ~ age + sex + edu_binary + ideo3 + 
                      password_binary + antivirus + twofactor + 
                      priorit + regularly_internet +
                      work_email + personal_email + online_banking +
                      online_shopping + socmedia_often + 
                      block_cat + gaming_bin, data = d)
coeftest(US_ransomware, vcov = vcovHC(US_ransomware, type = "HC1"))

SK_ransomware <- lm(ransomware ~ age + sex + edu_binary + ideo3 + 
                      password_binary + antivirus + twofactor + 
                      priorit + regularly_internet +
                      work_email + personal_email + online_banking +
                      online_shopping + socmedia_often + 
                      block_cat + gaming_bin, data = d2)
coeftest(SK_ransomware, vcov = vcovHC(SK_ransomware, type = "HC1"))


# DDoS
US_ddos <- lm(ddos ~ age + sex + edu_binary + ideo3 + 
                password_binary + antivirus + twofactor + 
                priorit + regularly_internet +
                work_email + personal_email + online_banking +
                online_shopping + socmedia_often + 
                block_cat + gaming_bin, data = d)
coeftest(US_ddos, vcov = vcovHC(US_ddos, type = "HC1"))

SK_ddos <- lm(ddos ~ age + sex + edu_binary + ideo3 + 
                password_binary + antivirus + twofactor + 
                priorit + regularly_internet +
                work_email + personal_email + online_banking +
                online_shopping + socmedia_often + 
                block_cat + gaming_bin, data = d2)
coeftest(SK_ddos, vcov = vcovHC(SK_ddos, type = "HC1"))



# cryptofraud
US_crypto_fraud <- lm(crypto_fraud ~ age + sex + edu_binary + ideo3 + 
                        password_binary + antivirus + twofactor + 
                        priorit + regularly_internet +
                        work_email + personal_email + online_banking +
                        online_shopping + socmedia_often + 
                        block_cat + gaming_bin, data = d)
coeftest(US_crypto_fraud, vcov = vcovHC(US_crypto_fraud, type = "HC1"))

SK_crypto_fraud <- lm(crypto_fraud ~ age + sex + edu_binary + ideo3 + 
                        password_binary + antivirus + twofactor + 
                        priorit + regularly_internet +
                        work_email + personal_email + online_banking +
                        online_shopping + socmedia_often + 
                        block_cat + gaming_bin, data = d2)
coeftest(SK_crypto_fraud, vcov = vcovHC(SK_crypto_fraud, type = "HC1"))

# cryptoattack
US_cryptoattack <- lm(crypto_attack ~ age + sex + edu_binary + ideo3 + 
                        password_binary + antivirus + twofactor + 
                        priorit + regularly_internet +
                        work_email + personal_email + online_banking +
                        online_shopping + socmedia_often + 
                        block_cat + gaming_bin, data = d)
coeftest(US_cryptoattack, vcov = vcovHC(US_cryptoattack, type = "HC1"))

SK_cryptoattack <- lm(crypto_attack ~ age + sex + edu_binary + ideo3 + 
                        password_binary + antivirus + twofactor + 
                        priorit + regularly_internet +
                        work_email + personal_email + online_banking +
                        online_shopping + socmedia_often + 
                        block_cat + gaming_bin, data = d2)
coeftest(SK_cryptoattack, vcov = vcovHC(SK_cryptoattack, type = "HC1"))
