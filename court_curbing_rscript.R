# HOW TO RUN:
# Put this script and court_curbing_panel.csv in the same folder
# Create a new empty folder called "results for judicial politics" within the folder which has the script and court_curbing_panel.csv
# Set the working directory to the folder with the script, court_curbing_panel.csv, and "results for judicial politics" folder
# (Session -> Set Working Directory -> To Source File Location)
# Run with Source with Echo to see all results

# FOR YOUR INFORMATION:
# Table 2 and Tables B2-B9 are saved as .html in the results folder (B2-B9 also appear in the Values section of the Environment)
# Table 1, Table B1 and Table 3 are not saved as files; they appear in the Data section of the Environment
# Figures 1, 2, B1 and B2 appear in the Plots pane (I saved them by hand with Export, 800 x 600)

# Packages I used:
library(texreg)
library(sandwich)
library(lmtest)

# Data (please put court_curbing_panel.csv and an empty folder called "results for judicial politics" in the working directory before running):
cc_panel <- read.csv("court_curbing_panel.csv")

# Data checks:
print(dim(cc_panel))                    # 441 rows (49 states x 9 years), 15 columns
print(length(unique(cc_panel$state)))   # 49 states (Nebraska excluded)
print(table(cc_panel$year))             # 49 states in every year, 2008 to 2016
print(sum(is.na(cc_panel)))             # 0 missing values

# Table 1: Descriptive statistics:
table1 <- data.frame(
  Variable = c("Curbing bills", "Party competition (4-year, t-1)", "Republican control",
               "State democracy (SDI)", "Federal index (t-1)", "Unemployment rate (%)"),
  Mean = c(mean(cc_panel$bills), mean(cc_panel$competition_4yr_lag1), mean(cc_panel$republican_control),
           mean(cc_panel$sdi_democracy), mean(cc_panel$fed_lag), mean(cc_panel$unemp)),
  Median = c(median(cc_panel$bills), median(cc_panel$competition_4yr_lag1), median(cc_panel$republican_control),
             median(cc_panel$sdi_democracy), median(cc_panel$fed_lag), median(cc_panel$unemp)),
  Mode = c(as.numeric(names(which.max(table(cc_panel$bills)))), NA,
           as.numeric(names(which.max(table(cc_panel$republican_control)))), NA, NA,
           as.numeric(names(which.max(table(cc_panel$unemp))))),
  SD   = c(sd(cc_panel$bills), sd(cc_panel$competition_4yr_lag1), sd(cc_panel$republican_control),
           sd(cc_panel$sdi_democracy), sd(cc_panel$fed_lag), sd(cc_panel$unemp)),
  Min  = c(min(cc_panel$bills), min(cc_panel$competition_4yr_lag1), min(cc_panel$republican_control),
           min(cc_panel$sdi_democracy), min(cc_panel$fed_lag), min(cc_panel$unemp)),
  Max  = c(max(cc_panel$bills), max(cc_panel$competition_4yr_lag1), max(cc_panel$republican_control),
           max(cc_panel$sdi_democracy), max(cc_panel$fed_lag), max(cc_panel$unemp))
)
table1[, 2:7] <- round(table1[, 2:7], 2)
print(table1)

# Check for Table 1 (no mode for these three: all 441 values are different):
length(unique(cc_panel$competition_4yr_lag1))
length(unique(cc_panel$sdi_democracy))
length(unique(cc_panel$fed_lag))

# State-years that have the lowest and highest values (added to Table 1 below):
print(sum(cc_panel$bills == 0))
print(cc_panel[cc_panel$bills == max(cc_panel$bills), c("state", "year", "bills")])
print(cc_panel[cc_panel$competition_4yr_lag1 == min(cc_panel$competition_4yr_lag1), c("state", "year", "competition_4yr_lag1")])
print(cc_panel[cc_panel$competition_4yr_lag1 == max(cc_panel$competition_4yr_lag1), c("state", "year", "competition_4yr_lag1")])
print(cc_panel[cc_panel$sdi_democracy == min(cc_panel$sdi_democracy), c("state", "year", "sdi_democracy")])
print(cc_panel[cc_panel$sdi_democracy == max(cc_panel$sdi_democracy), c("state", "year", "sdi_democracy")])
print(cc_panel[cc_panel$fed_lag == min(cc_panel$fed_lag), c("state", "year", "fed_lag")])
print(cc_panel[cc_panel$fed_lag == max(cc_panel$fed_lag), c("state", "year", "fed_lag")])
print(cc_panel[cc_panel$unemp == min(cc_panel$unemp), c("state", "year", "unemp")])
print(cc_panel[cc_panel$unemp == max(cc_panel$unemp), c("state", "year", "unemp")])

print(table(cc_panel$republican_control))   # 237 state-years at 0, 204 at 1

# Add the lowest and highest state-years (found above) to Table 1:
table1$Lowest <- c("164 state-years", "Wyoming 2014", "237 state-years",
                   "Tennessee 2016", "Wyoming 2016", "North Dakota 2014")
table1$Highest <- c("Tennessee 2012", "Maine 2012", "204 state-years",
                    "Washington 2012", "Hawaii 2012", "Nevada 2010")
print(table1)

# Figure 1: curbing bills per state-year:
barplot(table(cc_panel$bills),
        xlab = "Curbing bills introduced per state-year",
        ylab = "Number of state-years")

# Check for Figure 1 (bar heights):
print(table(cc_panel$bills))
print(sum(cc_panel$bills))

# Figure B1: supreme-court-only curbing bills per state-year:
barplot(table(cc_panel$bills_onlysc),
        xlab = "Supreme-court-only curbing bills introduced per state-year",
        ylab = "Number of state-years")

# Check for Figure B1 (bar heights and total bills, should be 206):
print(table(cc_panel$bills_onlysc))
print(sum(cc_panel$bills_onlysc))

# Figure B2: curbing bills per state-year, duplicates removed:
barplot(table(cc_panel$bills_noduplicates),
        xlab = "Curbing bills introduced per state-year (duplicates removed)",
        ylab = "Number of state-years")

# Check for Figure B2 (bar heights and total bills, should be 976):
print(table(cc_panel$bills_noduplicates))
print(sum(cc_panel$bills_noduplicates))

# Centre party competition on its mean, so beta 2 is the effect of Republican control at average competition:
cc_panel$competition_4yr_lag1 <- cc_panel$competition_4yr_lag1 - mean(cc_panel$competition_4yr_lag1)

# Model 1 (for H1): party competition and curbing bills:
model1 <- lm(bills ~ competition_4yr_lag1 + sdi_democracy + fed_lag + unemp +
               as.factor(state) + as.factor(year),
             data = cc_panel)

# Model 2 (for H2): adds Republican control and its interaction with party competition:
model2 <- lm(bills ~ competition_4yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
               as.factor(state) + as.factor(year),
             data = cc_panel)

# Number of observations check for Models 1 and 2 (both should use all 441 state-years):
nobs(model1)
nobs(model2)

# Standard errors clustered by state:
model1_cl <- coeftest(model1, vcov = vcovCL(model1, cluster = ~state))
model2_cl <- coeftest(model2, vcov = vcovCL(model2, cluster = ~state))

# Check for clustering (same estimate, only the standard error changes):
summary(model1)$coefficients["competition_4yr_lag1", ]
model1_cl["competition_4yr_lag1", ]
summary(model2)$coefficients["competition_4yr_lag1:republican_control", ]
model2_cl["competition_4yr_lag1:republican_control", ]

# Results for the main variables (state and year fixed effects not shown):
model1_cl[c("competition_4yr_lag1", "sdi_democracy", "fed_lag", "unemp"), ]
model2_cl[c("competition_4yr_lag1", "republican_control", "competition_4yr_lag1:republican_control",
            "sdi_democracy", "fed_lag", "unemp"), ]

# Table 2: main results (standard errors clustered by state):
screenreg(list(model1, model2),
          override.se = list(model1_cl[, 2], model2_cl[, 2]),
          override.pvalues = list(model1_cl[, 4], model2_cl[, 4]),
          custom.coef.map = list("competition_4yr_lag1" = "Party competition (t-1)",
                                 "republican_control" = "Republican control",
                                 "competition_4yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                                 "sdi_democracy" = "State democracy (SDI)",
                                 "fed_lag" = "Federal index (t-1)",
                                 "unemp" = "Unemployment rate"),
          digits = 3,
          custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. Party competition is mean-centred.")

# Saving Table 2 as a file:
htmlreg(list(model1, model2),
        override.se = list(model1_cl[, 2], model2_cl[, 2]),
        override.pvalues = list(model1_cl[, 4], model2_cl[, 4]),
        custom.coef.map = list("competition_4yr_lag1" = "Party competition (t-1)",
                               "republican_control" = "Republican control",
                               "competition_4yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                               "sdi_democracy" = "State democracy (SDI)",
                               "fed_lag" = "Federal index (t-1)",
                               "unemp" = "Unemployment rate"),
        digits = 3,
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. Party competition is mean-centred.",
        file = "results for judicial politics/table2_main_results.html")

# 95% confidence intervals for the two coefficients that will test H1 and H2 (clustered standard errors):
hypothesis  <- c("H1", "H2")
coefficient <- c("Beta 1: Party competition (t-1), Model 1",
                 "Beta 3: Party competition (t-1) x Republican control, Model 2")
estimate <- c(model1_cl["competition_4yr_lag1", 1],
              model2_cl["competition_4yr_lag1:republican_control", 1])
se       <- c(model1_cl["competition_4yr_lag1", 2],
              model2_cl["competition_4yr_lag1:republican_control", 2])
lower_ci <- estimate - 1.96 * se
upper_ci <- estimate + 1.96 * se
significant <- lower_ci > 0 | upper_ci < 0
ci_table <- data.frame(hypothesis, coefficient, estimate, se, lower_ci, upper_ci, significant)
ci_table

# Check for the confidence intervals (should match the "significant" column: p < 0.05 means TRUE):
model1_cl["competition_4yr_lag1", 4] < 0.05
model2_cl["competition_4yr_lag1:republican_control", 4] < 0.05

# Real-life size of beta 1: how much competition and bills change within a state (used in the findings):
within_competition <- sd(resid(lm(competition_4yr_lag1 ~ as.factor(state), data = cc_panel)))
within_bills       <- sd(resid(lm(bills ~ as.factor(state), data = cc_panel)))
within_competition                           # typical within-state change in competition (0.037)
within_bills                                 # typical within-state change in bills (2.69)
within_competition * estimate[1]             # beta 1 x typical change = extra bills (0.044)
within_competition * lower_ci[1]             # lower end of the CI x typical change (-0.56)
within_competition * upper_ci[1]             # upper end of the CI x typical change (0.65)

# Figure 2: party competition and curbing bills within states (Model 1):
# Step 1: bills compared with each state's usual level (state effects, year effects and controls removed):
leftover_bills <- resid(lm(bills ~ sdi_democracy + fed_lag + unemp +
                             as.factor(state) + as.factor(year), data = cc_panel))

# Step 2: party competition compared with each state's usual level (the same things removed):
leftover_competition <- resid(lm(competition_4yr_lag1 ~ sdi_democracy + fed_lag + unemp +
                                   as.factor(state) + as.factor(year), data = cc_panel))

# Step 3: scatterplot of the two:
plot(leftover_competition, leftover_bills,
     xlab = "Change in party competition within a state (t-1)",
     ylab = "Change in curbing bills within a state",
     col = rgb(0, 0, 0, 0.3),   # see-through grey dots, so overlapping dots show up darker
     pch = 16)                  # filled dots instead of empty circles

# Step 4: regression line through the dots:
figure2_line <- lm(leftover_bills ~ leftover_competition)
abline(figure2_line, col = "red")

# Check for Figure 2 (the slope should be 1.179, the same as beta 1 in Table 2):
coef(figure2_line)
model1_cl["competition_4yr_lag1", 1]

#ROBUSTNESS CHECKS that I used:

# New variable that I will use for robustness check 1 (bills is skewed, so we use log(bills + 1)):
cc_panel$log_bills <- log(cc_panel$bills + 1)

# Table B1: descriptive statistics for the robustness-check variables:
tableB1 <- data.frame(
  Variable = c("Curbing bills, log(bills + 1)", "Supreme-court-only curbing bills", "Any curbing bill introduced (1 = yes)",
               "Curbing bills, duplicates removed", "Party competition (10-year, t-1)", "State democracy (SDI)",
               "Republican control (corrected)"),
  Mean = c(mean(cc_panel$log_bills), mean(cc_panel$bills_onlysc), mean(cc_panel$any_introduced_bill),
           mean(cc_panel$bills_noduplicates), mean(cc_panel$competition_10yr_lag1), mean(cc_panel$sdi_democracy),
           mean(cc_panel$republican_control_corrected)),
  Median = c(median(cc_panel$log_bills), median(cc_panel$bills_onlysc), median(cc_panel$any_introduced_bill),
             median(cc_panel$bills_noduplicates), median(cc_panel$competition_10yr_lag1), median(cc_panel$sdi_democracy),
             median(cc_panel$republican_control_corrected)),
  Mode = c(as.numeric(names(which.max(table(cc_panel$log_bills)))), as.numeric(names(which.max(table(cc_panel$bills_onlysc)))),
           as.numeric(names(which.max(table(cc_panel$any_introduced_bill)))), as.numeric(names(which.max(table(cc_panel$bills_noduplicates)))),
           NA, NA, as.numeric(names(which.max(table(cc_panel$republican_control_corrected))))),
  SD   = c(sd(cc_panel$log_bills), sd(cc_panel$bills_onlysc), sd(cc_panel$any_introduced_bill),
           sd(cc_panel$bills_noduplicates), sd(cc_panel$competition_10yr_lag1), sd(cc_panel$sdi_democracy),
           sd(cc_panel$republican_control_corrected)),
  Min  = c(min(cc_panel$log_bills), min(cc_panel$bills_onlysc), min(cc_panel$any_introduced_bill),
           min(cc_panel$bills_noduplicates), min(cc_panel$competition_10yr_lag1), min(cc_panel$sdi_democracy),
           min(cc_panel$republican_control_corrected)),
  Max  = c(max(cc_panel$log_bills), max(cc_panel$bills_onlysc), max(cc_panel$any_introduced_bill),
           max(cc_panel$bills_noduplicates), max(cc_panel$competition_10yr_lag1), max(cc_panel$sdi_democracy),
           max(cc_panel$republican_control_corrected))
)
tableB1[, 2:7] <- round(tableB1[, 2:7], 2)
tableB1

# State-years that have the highest and lowest values (for Table B1):
cc_panel[cc_panel$bills_onlysc == max(cc_panel$bills_onlysc), c("state", "year", "bills_onlysc")]
cc_panel[cc_panel$bills_noduplicates == max(cc_panel$bills_noduplicates), c("state", "year", "bills_noduplicates")]
cc_panel[cc_panel$competition_10yr_lag1 == min(cc_panel$competition_10yr_lag1), c("state", "year", "competition_10yr_lag1")]
cc_panel[cc_panel$competition_10yr_lag1 == max(cc_panel$competition_10yr_lag1), c("state", "year", "competition_10yr_lag1")]
cc_panel[cc_panel$sdi_democracy == min(cc_panel$sdi_democracy), c("state", "year", "sdi_democracy")]
cc_panel[cc_panel$sdi_democracy == max(cc_panel$sdi_democracy), c("state", "year", "sdi_democracy")]

# Checks for Table B1 (277 state-years with a bill; 3 state-years where corrected Republican control differs):
sum(cc_panel$any_introduced_bill)
cc_panel[cc_panel$republican_control != cc_panel$republican_control_corrected,
         c("state", "year", "republican_control", "republican_control_corrected")]

# Row names used in every robustness table:
coef_names <- list("competition_4yr_lag1" = "Party competition (t-1)",
                   "republican_control" = "Republican control",
                   "competition_4yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                   "sdi_democracy" = "State democracy (SDI)",
                   "fed_lag" = "Federal index (t-1)",
                   "unemp" = "Unemployment rate")

# ROBUSTNESS CHECK 1: log(bills + 1) as the outcome:
model1_log <- lm(log_bills ~ competition_4yr_lag1 + sdi_democracy + fed_lag + unemp +
                   as.factor(state) + as.factor(year), data = cc_panel)
model2_log <- lm(log_bills ~ competition_4yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
                   as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 1 (both should be 441):
nobs(model1_log)
nobs(model2_log)

# Clustered standard errors for ROBUSTNESS CHECK 1:
model1_log_cl <- coeftest(model1_log, vcov = vcovCL(model1_log, cluster = ~state))
model2_log_cl <- coeftest(model2_log, vcov = vcovCL(model2_log, cluster = ~state))

# Table B2: main models next to the log models:
tableB2 <- screenreg(list(model1_cl, model1_log_cl, model2_cl, model2_log_cl),
                     custom.model.names = c("Model 1", "Model 1 (log)", "Model 2", "Model 2 (log)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names, digits = 3)
tableB2

# Saving Table B2 as a file:
htmlreg(list(model1_cl, model1_log_cl, model2_cl, model2_log_cl),
        custom.model.names = c("Model 1", "Model 1 (log)", "Model 2", "Model 2 (log)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names, digits = 3,
        file = "results for judicial politics/tableB2_log_bills.html")


# ROBUSTNESS CHECK 2: supreme-court-only bills as the outcome:
model1_sc_only <- lm(bills_onlysc ~ competition_4yr_lag1 + sdi_democracy + fed_lag + unemp +
                       as.factor(state) + as.factor(year), data = cc_panel)
model2_sc_only <- lm(bills_onlysc ~ competition_4yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
                       as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 2 (both should be 441):
nobs(model1_sc_only)
nobs(model2_sc_only)

# Clustered standard errors for ROBUSTNESS CHECK 2:
model1_sc_only_cl <- coeftest(model1_sc_only, vcov = vcovCL(model1_sc_only, cluster = ~state))
model2_sc_only_cl <- coeftest(model2_sc_only, vcov = vcovCL(model2_sc_only, cluster = ~state))

# Table B3: main models next to the supreme-court-only models:
tableB3 <- screenreg(list(model1_cl, model1_sc_only_cl, model2_cl, model2_sc_only_cl),
                     custom.model.names = c("Model 1", "Model 1 (SC only)", "Model 2", "Model 2 (SC only)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names, digits = 3)
tableB3

# Save Table B3 as a file:
htmlreg(list(model1_cl, model1_sc_only_cl, model2_cl, model2_sc_only_cl),
        custom.model.names = c("Model 1", "Model 1 (SC only)", "Model 2", "Model 2 (SC only)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names, digits = 3,
        file = "results for judicial politics/tableB3_supreme_court_only.html")


# ROBUSTNESS CHECK 3: yes/no outcome (1 = at least one curbing bill that year, 0 = none):
model1_any_bill <- lm(any_introduced_bill ~ competition_4yr_lag1 + sdi_democracy + fed_lag + unemp +
                        as.factor(state) + as.factor(year), data = cc_panel)
model2_any_bill <- lm(any_introduced_bill ~ competition_4yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
                        as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 3 (both should be 441):
nobs(model1_any_bill)
nobs(model2_any_bill)

# Clustered standard errors for ROBUSTNESS CHECK 3:
model1_any_bill_cl <- coeftest(model1_any_bill, vcov = vcovCL(model1_any_bill, cluster = ~state))
model2_any_bill_cl <- coeftest(model2_any_bill, vcov = vcovCL(model2_any_bill, cluster = ~state))

# Table B4: main models next to the yes/no models:
tableB4 <- screenreg(list(model1_cl, model1_any_bill_cl, model2_cl, model2_any_bill_cl),
                     custom.model.names = c("Model 1", "Model 1 (yes/no)", "Model 2", "Model 2 (yes/no)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names, digits = 3)
tableB4

# Save Table B4 as a file:
htmlreg(list(model1_cl, model1_any_bill_cl, model2_cl, model2_any_bill_cl),
        custom.model.names = c("Model 1", "Model 1 (yes/no)", "Model 2", "Model 2 (yes/no)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names, digits = 3,
        file = "results for judicial politics/tableB4_yes_no.html")


# ROBUSTNESS CHECK 4: curbing bills with duplicates removed as the outcome:
model1_no_duplicates <- lm(bills_noduplicates ~ competition_4yr_lag1 + sdi_democracy + fed_lag + unemp +
                             as.factor(state) + as.factor(year), data = cc_panel)
model2_no_duplicates <- lm(bills_noduplicates ~ competition_4yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
                             as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 4(both should be 441):
nobs(model1_no_duplicates)
nobs(model2_no_duplicates)

# Clustered standard errors for ROBUSTNESS CHECK 4:
model1_no_duplicates_cl <- coeftest(model1_no_duplicates, vcov = vcovCL(model1_no_duplicates, cluster = ~state))
model2_no_duplicates_cl <- coeftest(model2_no_duplicates, vcov = vcovCL(model2_no_duplicates, cluster = ~state))

# Table B5: main models next to the models with duplicates removed:
tableB5 <- screenreg(list(model1_cl, model1_no_duplicates_cl, model2_cl, model2_no_duplicates_cl),
                     custom.model.names = c("Model 1", "Model 1 (no duplicates)", "Model 2", "Model 2 (no duplicates)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names, digits = 3)
tableB5

# Save Table B5 as a file:
htmlreg(list(model1_cl, model1_no_duplicates_cl, model2_cl, model2_no_duplicates_cl),
        custom.model.names = c("Model 1", "Model 1 (no duplicates)", "Model 2", "Model 2 (no duplicates)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names, digits = 3,
        file = "results for judicial politics/tableB5_no_duplicates.html")


# ROBUSTNESS CHECK 5: models without the democracy control (SDI):
model1_no_sdi <- lm(bills ~ competition_4yr_lag1 + fed_lag + unemp +
                      as.factor(state) + as.factor(year), data = cc_panel)
model2_no_sdi <- lm(bills ~ competition_4yr_lag1 * republican_control + fed_lag + unemp +
                      as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 5 (both should be 441):
nobs(model1_no_sdi)
nobs(model2_no_sdi)

# Clustered standard errors for ROBUSTNESS CHECK 5:
model1_no_sdi_cl <- coeftest(model1_no_sdi, vcov = vcovCL(model1_no_sdi, cluster = ~state))
model2_no_sdi_cl <- coeftest(model2_no_sdi, vcov = vcovCL(model2_no_sdi, cluster = ~state))

# Table B6: main models next to the models without SDI:
tableB6 <- screenreg(list(model1_cl, model1_no_sdi_cl, model2_cl, model2_no_sdi_cl),
                     custom.model.names = c("Model 1", "Model 1 (no SDI)", "Model 2", "Model 2 (no SDI)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names, digits = 3)
tableB6

# Save Table B6 as a file:
htmlreg(list(model1_cl, model1_no_sdi_cl, model2_cl, model2_no_sdi_cl),
        custom.model.names = c("Model 1", "Model 1 (no SDI)", "Model 2", "Model 2 (no SDI)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names, digits = 3,
        file = "results for judicial politics/tableB6_no_sdi.html")


# Row names for ROBUSTNESS CHECK 6 (4-year and 10-year competition share the same row, so they line up in the table):
coef_names_10yr <- list("competition_4yr_lag1" = "Party competition (t-1)",
                        "competition_10yr_lag1" = "Party competition (t-1)",
                        "republican_control" = "Republican control",
                        "competition_4yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                        "competition_10yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                        "sdi_democracy" = "State democracy (SDI)",
                        "fed_lag" = "Federal index (t-1)",
                        "unemp" = "Unemployment rate")

# ROBUSTNESS CHECK 6: 10-year competition index instead of the 4-year index:
model1_10yr <- lm(bills ~ competition_10yr_lag1 + sdi_democracy + fed_lag + unemp +
                    as.factor(state) + as.factor(year), data = cc_panel)
model2_10yr <- lm(bills ~ competition_10yr_lag1 * republican_control + sdi_democracy + fed_lag + unemp +
                    as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 6 (both should be 441):
nobs(model1_10yr)
nobs(model2_10yr)

# Clustered standard errors for ROBUSTNESS CHECK 6:
model1_10yr_cl <- coeftest(model1_10yr, vcov = vcovCL(model1_10yr, cluster = ~state))
model2_10yr_cl <- coeftest(model2_10yr, vcov = vcovCL(model2_10yr, cluster = ~state))

# Table B7: main models next to the 10-year index models:
tableB7 <- screenreg(list(model1_cl, model1_10yr_cl, model2_cl, model2_10yr_cl),
                     custom.model.names = c("Model 1", "Model 1 (10-year)", "Model 2", "Model 2 (10-year)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names_10yr, digits = 3)
tableB7

# Save Table B7 as a file:
htmlreg(list(model1_cl, model1_10yr_cl, model2_cl, model2_10yr_cl),
        custom.model.names = c("Model 1", "Model 1 (10-year)", "Model 2", "Model 2 (10-year)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names_10yr, digits = 3,
        file = "results for judicial politics/tableB7_10yr_index.html")


# Row names for ROBUSTNESS CHECK 7 (original and corrected Republican control share the same row, so they line up in the table):
coef_names_rep <- list("competition_4yr_lag1" = "Party competition (t-1)",
                       "republican_control" = "Republican control",
                       "republican_control_corrected" = "Republican control",
                       "competition_4yr_lag1:republican_control" = "Party competition (t-1) x Republican control",
                       "competition_4yr_lag1:republican_control_corrected" = "Party competition (t-1) x Republican control",
                       "sdi_democracy" = "State democracy (SDI)",
                       "fed_lag" = "Federal index (t-1)",
                       "unemp" = "Unemployment rate")

# ROBUSTNESS CHECK 7: Model 2 with corrected Republican control (fixes Alaska 2008, Virginia 2012 and 2013):
model2_rep_corrected <- lm(bills ~ competition_4yr_lag1 * republican_control_corrected + sdi_democracy + fed_lag + unemp +
                             as.factor(state) + as.factor(year), data = cc_panel)

# Check for ROBUSTNESS CHECK 7 (should be 441):
nobs(model2_rep_corrected)

# Clustered standard errors for ROBUSTNESS CHECK 7:
model2_rep_corrected_cl <- coeftest(model2_rep_corrected, vcov = vcovCL(model2_rep_corrected, cluster = ~state))

# Table B8: main Model 2 next to Model 2 with corrected Republican control:
tableB8 <- screenreg(list(model2_cl, model2_rep_corrected_cl),
                     custom.model.names = c("Model 2", "Model 2 (corrected Rep. control)"),
                     custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
                     custom.coef.map = coef_names_rep, digits = 3)
tableB8

# Save Table B8 as a file:
htmlreg(list(model2_cl, model2_rep_corrected_cl),
        custom.model.names = c("Model 2", "Model 2 (corrected Rep. control)"),
        custom.note = "Standard errors clustered by state in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown. N = 441.",
        custom.coef.map = coef_names_rep, digits = 3,
        file = "results for judicial politics/tableB8_rep_corrected.html")


# Main Results with UNCLUSTERED STANDARD ERRORS for comparison:
tableB9 <- screenreg(list(model1, model2),
                     custom.coef.map = coef_names, digits = 3,
                     custom.note = "Normal (unclustered) standard errors in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown.")
tableB9

# Save Table B9 as a file:
htmlreg(list(model1, model2),
        custom.coef.map = coef_names, digits = 3,
        custom.note = "Normal (unclustered) standard errors in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. State and year fixed effects included but not shown.",
        file = "results for judicial politics/tableB9_normal_se.html")

# 95% confidence intervals with normal (unclustered) standard errors, for comparison with Table B9:
estimate_normal <- c(summary(model1)$coefficients["competition_4yr_lag1", 1],
                     summary(model2)$coefficients["competition_4yr_lag1:republican_control", 1])
se_normal       <- c(summary(model1)$coefficients["competition_4yr_lag1", 2],
                     summary(model2)$coefficients["competition_4yr_lag1:republican_control", 2])
lower_ci_normal <- estimate_normal - 1.96 * se_normal
upper_ci_normal <- estimate_normal + 1.96 * se_normal
significant_normal <- lower_ci_normal > 0 | upper_ci_normal < 0
ci_table_normal <- data.frame(hypothesis, coefficient, estimate_normal, se_normal,
                              lower_ci_normal, upper_ci_normal, significant_normal)
ci_table_normal

# Check for the unclustered confidence intervals (R's own confint should give very similar bounds):
confint(model1)["competition_4yr_lag1", ]
confint(model2)["competition_4yr_lag1:republican_control", ]



# Table 3: summary of beta 1 (H1) and beta 3 (H2) in the main models and all 7 robustness checks (clustered standard errors):
check <- c("Main models", "1. log(bills + 1)", "2. Supreme-court-only bills", "3. Yes/no outcome",
           "4. Duplicates removed", "5. Without SDI", "6. 10-year competition index", "7. Corrected Republican control")

# Beta 1 (party competition) and its standard error from each Model 1 (check 7 has no Model 1, so NA):
beta1 <- c(model1_cl["competition_4yr_lag1", 1], model1_log_cl["competition_4yr_lag1", 1],
           model1_sc_only_cl["competition_4yr_lag1", 1], model1_any_bill_cl["competition_4yr_lag1", 1],
           model1_no_duplicates_cl["competition_4yr_lag1", 1], model1_no_sdi_cl["competition_4yr_lag1", 1],
           model1_10yr_cl["competition_10yr_lag1", 1], NA)
se1   <- c(model1_cl["competition_4yr_lag1", 2], model1_log_cl["competition_4yr_lag1", 2],
           model1_sc_only_cl["competition_4yr_lag1", 2], model1_any_bill_cl["competition_4yr_lag1", 2],
           model1_no_duplicates_cl["competition_4yr_lag1", 2], model1_no_sdi_cl["competition_4yr_lag1", 2],
           model1_10yr_cl["competition_10yr_lag1", 2], NA)

# Beta 3 (competition x Republican control) and its standard error from each Model 2:
beta3 <- c(model2_cl["competition_4yr_lag1:republican_control", 1], model2_log_cl["competition_4yr_lag1:republican_control", 1],
           model2_sc_only_cl["competition_4yr_lag1:republican_control", 1], model2_any_bill_cl["competition_4yr_lag1:republican_control", 1],
           model2_no_duplicates_cl["competition_4yr_lag1:republican_control", 1], model2_no_sdi_cl["competition_4yr_lag1:republican_control", 1],
           model2_10yr_cl["competition_10yr_lag1:republican_control", 1], model2_rep_corrected_cl["competition_4yr_lag1:republican_control_corrected", 1])
se3   <- c(model2_cl["competition_4yr_lag1:republican_control", 2], model2_log_cl["competition_4yr_lag1:republican_control", 2],
           model2_sc_only_cl["competition_4yr_lag1:republican_control", 2], model2_any_bill_cl["competition_4yr_lag1:republican_control", 2],
           model2_no_duplicates_cl["competition_4yr_lag1:republican_control", 2], model2_no_sdi_cl["competition_4yr_lag1:republican_control", 2],
           model2_10yr_cl["competition_10yr_lag1:republican_control", 2], model2_rep_corrected_cl["competition_4yr_lag1:republican_control_corrected", 2])

# 95% confidence intervals and significant yes/no:
lower1 <- beta1 - 1.96 * se1
upper1 <- beta1 + 1.96 * se1
significant1 <- lower1 > 0 | upper1 < 0
lower3 <- beta3 - 1.96 * se3
upper3 <- beta3 + 1.96 * se3
significant3 <- lower3 > 0 | upper3 < 0

# Put it all in one Table and round to 3 decimals:
table3 <- data.frame(check, beta1, lower1, upper1, significant1, beta3, lower3, upper3, significant3)
table3[, c(2, 3, 4, 6, 7, 8)] <- round(table3[, c(2, 3, 4, 6, 7, 8)], 3)
table3

# Check for Table 3 (row 1 should match ci_table in the 95% confidence intervals section above):
ci_table