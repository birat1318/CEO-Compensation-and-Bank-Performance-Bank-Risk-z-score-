# Load libraries
library(readxl)
library(dplyr)
library(plm)
library(car)
library(lmtest)
library(sandwich)
# Load the data
data <- read_excel("C:/Users/birat/OneDrive/Desktop/Study Materials/Semester VIII (Final)/Thesis/Major Variables (COMP-PERF).xlsx")
# View variable names
names(data)
# Rename 'Bank Name' to 'Bank' (For Panel Data Formation)
data <- data %>% rename(Bank = `Bank Name`)
#Data Cleaning
data_clean <- data %>%
  filter(complete.cases(COMP,TQ, ROE, ROA, BSIZE, BAGE, BLEV, COVID, MERGER, BSTAB, NPLR, INF, GDPR, Bank, Year))
data_clean <- data_clean %>%
  mutate(
    COMP = as.numeric(COMP),
    BSTAB = as.numeric(BSTAB),
    ROA = as.numeric(ROA),
    ROE = as.numeric(ROE),
    BSIZE = as.numeric(BSIZE),
    BLEV = as.numeric(BLEV),
    BAGE = as.numeric(BAGE),
    TQ = as.numeric(TQ),
    NPLR = as.numeric(NPLR),
    INF = as.numeric(INF),
    GDPR = as.numeric(GDPR),
    COVID = as.factor(COVID),    # Assuming 0/1 dummy
    MERGER = as.factor(MERGER)   # Assuming 0/1 dummy
  )

pdata <- pdata.frame(data_clean, index = c("Bank", "Year"))
#Rechecking for Data Cleaning
names(data_clean)
summary(data_clean)

#SPOTTING OUTLIERS 

# Load required package
library(dplyr)

# Create a function to flag outliers using z-score
flag_outliers_z <- function(x) {
  z <- scale(x)
  return(abs(z) > 3)
}

# Select continuous variables
continuous_vars <- c("TQ", "ROE", "COMP", "BSIZE", "BLEV", "BAGE", "INF", "GDPR", "BSTAB", "NPLR")

# Identify outliers in each variable
outlier_flags <- pdata %>%
  select(all_of(continuous_vars)) %>%
  mutate(across(everything(), flag_outliers_z))

# Count outliers per variable
sapply(outlier_flags, sum, na.rm = TRUE)

# Ensure the DescTools package is loaded
library(DescTools)

# WINSORIZING THE OUTLIERS to all continuous variables (1st–99th percentile)
winsorise_vec <- function(x, p = c(0.01, 0.99)) {
  q <- quantile(x, probs = p, na.rm = TRUE)
  x[x < q[1]] <- q[1]
  x[x > q[2]] <- q[2]
  x
}

pdata_wins <- pdata %>%
  mutate(across(all_of(continuous_vars), winsorise_vec))
summary(pdata[continuous_vars])        # before
summary(pdata_wins[continuous_vars])   # after – min/max should be at 1st/99th pct



# Check summary after treatment
summary(pdata_wins[continuous_vars])

#OUTLIER BOX PLOTS
# Load necessary library
library(ggplot2)
library(tidyr)

# Combine pdata and pdata_wins for before-after comparison
pdata_long <- pdata %>%
  select(all_of(continuous_vars)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  mutate(Type = "Before Winsorization")

pdata_wins_long <- pdata_wins %>%
  select(all_of(continuous_vars)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value") %>%
  mutate(Type = "After Winsorization")

# Combine both
combined_data <- bind_rows(pdata_long, pdata_wins_long)

# Plot side-by-side boxplots
ggplot(combined_data, aes(x = Type, y = Value, fill = Type)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 1) +
  facet_wrap(~Variable, scales = "free", ncol = 3) +
  labs(title = "Before and After Winsorization of Variables",
       y = "Value", x = "") +
  theme_minimal() +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold", size = 10))


#DESCRIPTIVES
library(psych)
library(dplyr)
library(tibble)
library(flextable)
library(officer)

vars <- data_clean %>% select(COMP, ROE, TQ, BSIZE, BLEV, BAGE, BSTAB, GDPR, INF)

desc_stats <- describe(vars) %>%
  select(mean, sd, min, max, n) %>%
  round(3)
desc_stats <- desc_stats %>%
  rename(
    Mean = mean,
    `Std Dev.` = sd,
    Min = min,
    Max = max,
    N = n
  ) %>%
  rownames_to_column(var = "Variable")

ft <- flextable(desc_stats) %>%
  autofit() %>%
  set_table_properties(layout = "autofit") %>%
  theme_booktabs()

doc <- read_docx() %>%
  body_add_par("Table: Descriptive Statistics (APA Style)", style = "heading 1") %>%
  body_add_flextable(ft)

print(doc, target = "Descriptive_Statistics_APAff.docx")

#CORRELATION
# Load required packages
library(psych)
library(Hmisc)
library(flextable)
library(officer)
library(dplyr)

vars <- data_clean %>% select(COMP, ROE, TQ, BSIZE, BLEV, BAGE, BSTAB, GDPR, INF)
desc <- psych::describe(vars)[, c("mean","sd")]
desc <- round(desc, 2)

# 3. Get correlation matrix and p-values
cors <- Hmisc::rcorr(as.matrix(vars))
r <- cors$r
p <- cors$P

n <- nrow(vars)
z <- 0.5 * log((1+r)/(1-r))
se <- 1/sqrt(n-3)
ci_lower <- tanh(z - 1.96 * se)
ci_upper <- tanh(z + 1.96 * se)

make_cell <- function(i,j) {
  if (i==j) return("") # blank diagonal
  est <- sprintf("%.2f", r[i,j])
  ci <- sprintf("[%.2f, %.2f]", ci_lower[i,j], ci_upper[i,j])
  star <- ifelse(p[i,j]<0.01, "**", ifelse(p[i,j]<0.05, "*",""))
  return(paste0(est, star, "\n", ci))
}

cor_df <- data.frame(
  Variable = c("COMP","ROE", "TQ", "BSIZE","BLEV","BAGE","BSTAB","GDPR", "INF"),
  M = desc$mean,
  SD = desc$sd,
  stringsAsFactors = FALSE
)

for (j in 1:ncol(vars)) {
  cor_df[[as.character(j)]] <- sapply(1:nrow(cor_df), function(i) make_cell(i,j))
}

cor_df <- cor_df[, c(1:3, 4:ncol(cor_df))]

# 7. Create APA-style flextable
ft <- flextable(cor_df) %>%
  autofit() %>%
  set_table_properties(layout = "autofit") %>%
  theme_booktabs()

# 8. Add the note
note_text <- "Note. M and SD are mean and standard deviation. Values in square brackets indicate the 95% confidence intervals for each correlation. * indicates p < .05. ** indicates p < .01."

doc <- read_docx() %>%
  body_add_par("Table 1\nDescriptive statistics and correlations with confidence intervals", style = "heading 1") %>%
  body_add_flextable(ft) %>%
  body_add_par(note_text)

# 9. Save to Word file
print(doc, target = "Descriptives_and_Correlations_APAffx2.docx")

# MULTICOLLINEARITY TEST (Assumptions Tests)
library(plm)
# Run standard plm model
lm_model <- lm(ROE ~ COMP + BSIZE + BAGE + BLEV + COVID + MERGER + GDPR + INF, data = data_clean)

# Calculating VIFs
library(car)
vif_values <- vif(lm_model)

# Creating APA-style table
library(flextable)
library(officer)

vif_table <- data.frame(Variable = names(vif_values), VIF = round(vif_values, 2))
vif_flex <- flextable(vif_table)
vif_flex <- autofit(vif_flex)

# Export to Word
doc <- read_docx()
doc <- body_add_par(doc, "Table 1: Multicollinearity Test (VIF Values)", style = "heading 1")
doc <- body_add_flextable(doc, value = vif_flex)
print(doc, target = "APA_Multicollinearityff.docx")

#Auto-Correlation
# Load packages
library(plm)
library(lmtest)

# Load required library
# Run a model 
fe_model <- plm(ROE ~ COMP + BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR,
                data = pdata_wins, model = "within")

# Extract residuals and fitted values
res <- residuals(fe_model)
fit <- fitted(fe_model)


library(plm)
# Wooldridge test for autocorrelation
fe_model <- plm(BSTAB ~ COMP + BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR,
                data = pdata_wins, model = "within")
pwartest(fe_model)   # or re_model or pooled_model
#REGRESSION MODELS
library(plm)
library(lmtest)
library(apaTables)
library(officer)
library(flextable)
library(broom)
#COMP on ROE
# Run models with interaction
pool_model1 <- plm(ROE ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "pooling")
fe_model1 <- plm(ROE ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "within")
re_model1 <- plm(ROE ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "random")
summary(pool_model1)
summary(fe_model1)
summary(re_model1)

#Model Fit Tests
#F-Test (FE vs Pooled)
pFtest(fe_model1, pool_model1)
#BP LM Test (RE vs Pooled)
plmtest(pool_model1, type = "bp")
#Hausman Test (FE vs RE)
phtest(fe_model1, re_model1)


#COMP on TQ
# Run models with interaction
pool_model2 <- plm(TQ ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "pooling")
fe_model2 <- plm(TQ ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "within")
re_model2 <- plm(TQ ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "random")
summary(pool_model2)
summary(fe_model2)
summary(re_model2)

#Model Fit Tests
# F-Test (FE vs Pooled)
pFtest(fe_model2, pool_model2)
# BP LM Test (RE vs Pooled)
plmtest(pool_model2, type = "bp")
# Hausman Test (FE vs RE)
phtest(fe_model2, re_model2)

#COMP on BSTAB
# Run models with interaction
pool_model3 <- plm(BSTAB ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "pooling")
fe_model3 <- plm(BSTAB ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "within")
re_model3 <- plm(BSTAB ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "random")
summary(pool_model3)
summary(fe_model3)
summary(re_model3)

#Model Fit Tests
# F-Test (FE vs Pooled)
pFtest(fe_model3, pool_model3)
# BP LM Test (RE vs Pooled)
plmtest(pool_model3, type = "bp")
# Hausman Test (FE vs RE)
phtest(fe_model3, re_model3)
#Autocorrelation Test
# Autocorrelation test for ROE
library(plm)
pbgtest(re_model1)
#Autocorrelation Test for TQ
pbgtest(fe_model2)
#Autocorrelation Test for TQ
pbgtest(re_model3)


#Robust SE Models

fe_model2   <- plm(TQ ~ COMP + BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR,
                   data = pdata_wins, model = "within")

library(sandwich)
# Driscoll-Kraay robust standard errors with lag 2
clust_var <- "Bank"  
#Driscoll–Kraay adds cross‑sectional dependence robustness
fe_dk_vcov <- vcovSCC(fe_model2, type = "HC1", maxlag = 4)  # lag = 4 ⇒ yearly data up to quartic autocorr
fe_dk      <- coeftest(fe_model2, vcov = fe_dk_vcov)

fe_dk                # FE, Driscoll–Kraay SE (auto/hetero + cross‑sec)


#Robust SE for BR model (Random Model)
library(plm)
library(lmtest)
library(sandwich)
re_model3   <- plm(BSTAB~ COMP + BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR,
                   data = pdata_wins, model = "random")

# Robust SE: Heteroscedasticity + Autocorrelation adjusted (clustered by group)
robust_se_re <- vcovHC(re_model3, type = "HC1", cluster = "group")

# Summary with robust SE
coeftest(re_model3, vcov = robust_se_re)
waldtest(re_model3, vcov = robust_se_re, test = "F")

library(plm)
library(lmtest)
library(sandwich)
re_model1 <- plm(ROE ~ COMP+ BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR, data = pdata_wins, model = "random")
# Robust SE: Heteroscedasticity + Autocorrelation adjusted (clustered by group)
robust_se_re <- vcovHC(re_model1, type = "HC1", cluster = "group")

# Summary with robust SE
coeftest(re_model1, vcov = robust_se_re)

#PLOTS
#Residuals Normality
library(plm)
fe_model <- plm(TQ ~ COMP + BSIZE + BLEV + BAGE + COVID + MERGER + INF + GDPR,
                data = pdata_wins, model = "within")
residuals_fe <- residuals(fe_model)
shapiro.test(residuals_fe)
# Histogram
hist(residuals_fe, breaks = 20, main = "Histogram of Residuals", col = "skyblue")

# Q-Q Plot
qqnorm(residuals_fe)
qqline(residuals_fe, col = "red")








