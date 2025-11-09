# Required packages
library(ggplot2)
library(dplyr)
library(lmtest)     # for coeftest()
library(sandwich)   # for vcovHC()

# Labels
nice <- c(
  age                   = "Age",
  sexFemale             = "Gender: Female (Ref. Male)",
  edu_binary = "College (Ref. High School or Below)",
  ideo3Moderate         = "Ideology: Moderate (Ref. Conserrvative)",
  ideo3Liberal     = "Ideology: Liberal (Ref. Conservative)",
  password_binary1    = "Change Password",
  antivirus          = "Use Antivirus",
  twofactor          = "Use Two-Factor",
  twofactorYes          = "Use Two-Factor",
  prioritYes            = "Prior IT",
  regularly_internetYes = "Use Internet Regularly",
  work_email         = "Use Separate Work Email",
  personal_emailYes     = "Use Separate Personal Email",
  personal_email     = "Use Separate Personal Email",
  online_banking     = "Use Online Banking",
  online_bankingOften     = "Use Online Banking",
  online_bankingYes     = "Use Online Banking",
  online_shopping    = "Online Shopping",
  online_shoppingOften    = "Online Shopping",
  socmedia_often      = "Social Media",
  block_catoften   = "Block: Often (Ref. Never)",
  block_catsometime   = "Block: Sometimes (Ref. Never)",
  socmedia_oftenOften   = "Social Media Use",
  gaming_bin         = "Online Gaming"
)

get_coef_ci <- function(model, country) {
  vc <- vcovHC(model, type = "HC1")      # robust (HC1) variance
  ct <- coeftest(model, vcov = vc)
  data.frame(
    term     = rownames(ct),
    estimate = ct[, 1],
    se       = ct[, 2],
    lo       = ct[, 1] - 1.96 * ct[, 2],
    hi       = ct[, 1] + 1.96 * ct[, 2],
    country  = country
  )
}
# Ransom
us_df <- get_coef_ci(US_ransomware, "US")
sk_df <- get_coef_ci(SK_ransomware, "SK")
df <- rbind(us_df, sk_df)
df <- subset(df, term != "(Intercept)")
df <- df[order(df$term, df$country), ]

df$term <- ifelse(!is.na(nice[df$term]), nice[df$term], df$term)
df <- df %>%
  dplyr::group_by(term) %>%
  dplyr::mutate(order_stat = mean(estimate, na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(desc(order_stat), country)
df$y_label <- paste(df$term, "—", df$country)
df$y_label <- factor(df$y_label, levels = rev(df$y_label))

ggplot(df, aes(x = estimate, y = y_label, color = country)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = lo, xend = hi, yend = y_label), linewidth = 0.7) +
  geom_point(size = 2) +
  labs(x = "Coefficient (Linear Probability Model)",
       y = NULL,
       title = "Ransomware: US vs SK (95% CI)",
       color = "Country") +
  theme_classic()
ggsave("ransomware_us_sk.png", last_plot(), width = 7, height = 6, dpi = 300)

#DDoS
us_df <- get_coef_ci(US_ddos, "US")
sk_df <- get_coef_ci(SK_ddos, "SK")
df <- rbind(us_df, sk_df)
df <- subset(df, term != "(Intercept)")
df <- df[order(df$term, df$country), ]
df$term <- ifelse(!is.na(nice[df$term]), nice[df$term], df$term)
df <- df %>%
  dplyr::group_by(term) %>%
  dplyr::mutate(order_stat = mean(estimate, na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(desc(order_stat), country)
df$y_label <- paste(df$term, "—", df$country)
df$y_label <- factor(df$y_label, levels = rev(df$y_label))

ggplot(df, aes(x = estimate, y = y_label, color = country)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = lo, xend = hi, yend = y_label), linewidth = 0.7) +
  geom_point(size = 2) +
  labs(x = "Coefficient (Linear Probability Model)",
       y = NULL,
       title = "DDoS: US vs SK (95% CI)",
       color = "Country") +
  theme_classic()

ggsave("ddos_us_sk.png", last_plot(), width = 7, height = 6, dpi = 300)

# Crypto Attack
us_df <- get_coef_ci(US_cryptoattack, "US")
sk_df <- get_coef_ci(SK_cryptoattack, "SK")
df <- rbind(us_df, sk_df)
df <- subset(df, term != "(Intercept)")
df <- df[order(df$term, df$country), ]
df$term <- ifelse(!is.na(nice[df$term]), nice[df$term], df$term)

df <- df %>%
  dplyr::group_by(term) %>%
  dplyr::mutate(order_stat = mean(estimate, na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(desc(order_stat), country)

df$y_label <- paste(df$term, "—", df$country)
df$y_label <- factor(df$y_label, levels = rev(unique(df$y_label)))

ggplot(df, aes(x = estimate, y = y_label, color = country)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = lo, xend = hi, yend = y_label), linewidth = 0.7) +
  geom_point(size = 2) +
  labs(x = "Coefficient (Linear Probability Model)",
       y = NULL,
       title = "Crypto Attack: US vs SK (95% CI)",
       color = "Country") +
  theme_classic()
ggsave("cryptoattack_us_sk.png", last_plot(), width = 7, height = 6, dpi = 300)



# Crypto Fraud
us_df <- get_coef_ci(US_crypto_fraud, "US")
sk_df <- get_coef_ci(SK_crypto_fraud, "SK")
df <- rbind(us_df, sk_df)
df <- subset(df, term != "(Intercept)")
df <- df[order(df$term, df$country), ]
df$term <- ifelse(!is.na(nice[df$term]), nice[df$term], df$term)

df <- df %>%
  dplyr::group_by(term) %>%
  dplyr::mutate(order_stat = mean(estimate, na.rm = TRUE)) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(desc(order_stat), country)

df$y_label <- paste(df$term, "—", df$country)
df$y_label <- factor(df$y_label, levels = rev(unique(df$y_label)))


ggplot(df, aes(x = estimate, y = y_label, color = country)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_segment(aes(x = lo, xend = hi, yend = y_label), linewidth = 0.7) +
  geom_point(size = 2) +
  labs(x = "Coefficient (Linear Probability Model)",
       y = NULL,
       title = "Crypto Fraud: US vs SK (95% CI)",
       color = "Country") +
  theme_classic()
ggsave("cryptofraud_us_sk.png", last_plot(), width = 7, height = 6, dpi = 300)

