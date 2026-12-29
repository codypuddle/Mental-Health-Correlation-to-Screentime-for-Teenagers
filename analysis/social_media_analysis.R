# =====================================================================================
# Complete Analysis Script (updated)
# Dataset: Social_media_impact_on_life.csv (must be in getwd())
# Run this whole file top to bottom in a fresh R session.
# =====================================================================================


# =====================================================================================
# D1. LOAD, FILTER, DESCRIBE
# =====================================================================================
TikTokData <- read.csv("Social_media_impact_on_life.csv", stringsAsFactors = FALSE)
TikTokData$plat <- ifelse(TikTokData$Primary_Platform == "X (Twitter)", "X",
                          TikTokData$Primary_Platform)


TikTokData3 <- TikTokData[TikTokData$plat %in% c("TikTok", "YouTube", "X"), ]
TikTokData3$plat <- factor(TikTokData3$plat, levels = c("TikTok", "YouTube", "X"))
stopifnot(nrow(TikTokData) == 4500, nrow(TikTokData3) == 2250)


# TikTok users only (used by R1)
tk <- TikTokData3[TikTokData3$plat == "TikTok", ]


# Summaries used everywhere below
tot_hours <- tapply(TikTokData3$Daily_Usage_Hours,    TikTokData3$plat, sum)
avg_hours <- tapply(TikTokData3$Daily_Usage_Hours,    TikTokData3$plat, mean)
avg_sleep <- tapply(TikTokData3$Sleep_Duration_Hours, TikTokData3$plat, mean)
avg_mhi   <- tapply(TikTokData3$Mental_Health_Index,  TikTokData3$plat, mean)
n_counts  <- table(TikTokData3$plat)


cols3 <- c("firebrick", "grey70", "grey70")


# ---- D1 table on p.3: user bases, gender counts, averages ------------------------------
print(n_counts)


# Gender counts by platform, including row and column totals
# This is the table used for the gender-counts table in the report.
gender_counts <- addmargins(
  table(TikTokData3$plat, TikTokData3$Gender, useNA = "ifany")
)
print(gender_counts)


print(round(rbind(avg_hours, avg_sleep, avg_mhi), 3))
print(round(tot_hours, 1))




# =====================================================================================
# N1 - N3: NUMBERS
# Each block has the PITCH number (Part 1) and then the HONEST version (Part 2).
# The summary objects are defined in D1 above. N2 now reports platform means
# without showing their spread; Part 2 code prints the variability for the honest comparison.
# The line marked "as written in the report" repeats the arithmetic with the rounded
# table values (5.33, 6.68, ...) so it matches the numbers printed in the report.
# =====================================================================================


# -------------------------------------------------------------------------------------
# N1. TikTok's average daily hours scaled to a year, in 24-hour days ("81 full days")
# -------------------------------------------------------------------------------------
# Pitch
N1_hours <- as.numeric(avg_hours["TikTok"]) * 365     # 1945.8 hours per year
N1_days  <- N1_hours / 24                             # 81.08 days, reported as "81 full days"
cat(sprintf("N1: %.1f hrs/yr = %.2f days (TikTok)\n", N1_hours, N1_days))
# as written in the report (rounded 5.33 hrs/day):
5.33 * 365                                            # 1945.45 hours per year
5.33 * 365 / 24                                       # 81.06 days


# Honest version: the same calculation for every platform
round(avg_hours, 2)                                   # 5.33, 5.25, 5.14 hours per day
round(avg_hours * 365 / 24, 2)                        # 81.08, 79.82, 78.22 days


# -------------------------------------------------------------------------------------
# N2. Total daily hours, TikTok minus X (average x group size)
# Technique: totals instead of per-person averages.
# -------------------------------------------------------------------------------------
# Pitch
round(tot_hours, 1)                                   # 6535.8, 4293.1, 1059.5 hours per day
N2 <- as.numeric(avg_hours["TikTok"] * n_counts["TikTok"] -
                 avg_hours["X"]      * n_counts["X"])
cat(sprintf("N2: %.1f more hours per day than X\n", N2))    # 5476.2
# as written in the report: (5.33 x 1226) - (5.14 x 206)
5.33 * 1226 - 5.14 * 206                              # 5475.74 - rounded to 5476


# Honest version: average per student
round(avg_hours, 2)                                   # 5.33, 5.25, 5.14
round(avg_hours["TikTok"] - avg_hours["X"], 2)        # 0.19 hours per student
round(60 * (avg_hours["TikTok"] - avg_hours["X"]), 1) # 11.3 minutes per student per day


# -------------------------------------------------------------------------------------
# N3. Sleep gap between TikTok and X, scaled to a year ("47 fewer hours")
# -------------------------------------------------------------------------------------
# Pitch
gap_sleep <- as.numeric(avg_sleep["X"] - avg_sleep["TikTok"])   # 0.130 hours per night
N3 <- gap_sleep * 365
cat(sprintf("N3: %.2f fewer sleep hrs/yr than X\n", N3))        # 47.46
# as written in the report: (6.81 - 6.68) x 365
(6.81 - 6.68) * 365                                   # 47.45


# Honest version: the gap per night
round(avg_sleep, 2)                                   # 6.68, 6.72, 6.81 hours per night
round(gap_sleep, 3)                                   # 0.13 hours per night
round(60 * gap_sleep, 1)                              # 7.8 minutes per night


# =====================================================================================
# REGRESSION MODELS
# =====================================================================================
m1 <- lm(Mental_Health_Index ~ Daily_Usage_Hours, data = tk)
m2 <- lm(Mental_Health_Index ~ Daily_Usage_Hours + Sleep_Duration_Hours + Age,
         data = TikTokData3)


# =====================================================================================
# G1: share of all daily social media hours, by platform (pie chart, totals)
# =====================================================================================
G1 <- function() {
  op <- par(mar = c(1, 1, 3, 1)); on.exit(par(op))
  tot <- tapply(TikTokData3$Daily_Usage_Hours, TikTokData3$plat, sum)
  pct <- 100 * tot / sum(tot)
  lab <- sprintf("%s\n%s hrs (%.0f%%)", names(tot),
                 format(round(tot), big.mark = ","), pct)
  pie(tot, labels = lab, col = c("firebrick", "grey70", "grey85"),
      border = "white", clockwise = TRUE, init.angle = 90, radius = 0.65, cex = 0.95,
      main = "\nTikTok Takes the Biggest Slice\nof Student Screen Time", cex.main = 2)
}


# =====================================================================================
# G2: heavy users only (cherry-picked 8+ hour cutoff, TikTok only, raw counts)
# =====================================================================================
G2 <- function() {
  op <- par(mar = c(4.2, 5, 2.8, 1), las = 1); on.exit(par(op))
  hrs   <- TikTokData3$Daily_Usage_Hours[TikTokData3$plat == "TikTok"]
  heavy <- hrs[hrs >= 8]
  h <- hist(heavy, breaks = seq(8, 15, by = 1), right = FALSE, plot = FALSE)
  bp <- barplot(h$counts, names.arg = paste0(8:14, "-", 9:15), space = 0,
                col = "firebrick", ylim = c(0, 80),
                xlab = "Daily hours on TikTok", ylab = "Number of students",
                main = sprintf("\n%d TikTok Students Spend\n8+ Hours a Day", length(heavy)),
                cex.main = 2)
  text(bp, h$counts, labels = h$counts, pos = 3, cex = 1.2)
}


# =====================================================================================
# G3: average sleep per night (zoomed y-axis)
# =====================================================================================
G3 <- function() {
  op <- par(mar = c(4.2, 5, 2.8, 1), las = 1); on.exit(par(op))
  annual_sleep <- avg_sleep
  bp <- barplot(annual_sleep, col = cols3, ylim = c(6.60, 6.90), xpd = FALSE,
                ylab = "Average Sleep Hours per Night (Per Person)",
                main = "TikTok Users Get the Least Sleep", cex.main = 2)
  text(bp, annual_sleep, labels = format(round(annual_sleep, 1.5), big.mark = ","),
       pos = 3, cex = 0.9)
}


# =====================================================================================
# G4: cherry-picked age group (16-year-olds), no spread, zoomed y-axis
# =====================================================================================
G4 <- function() {
  op <- par(mar = c(4.2, 5, 2.8, 1), las = 1); on.exit(par(op))
  s16   <- TikTokData3[TikTokData3$Age == 16, ]
  mhi16 <- tapply(s16$Mental_Health_Index, s16$plat, mean)   # TikTok, YouTube, X
  bp <- barplot(mhi16, col = cols3, ylim = c(76, 88), xpd = FALSE,
                ylab = "Average mental health score (age 16)",
                main = "\nThe Wellbeing Gap: TikTok vs. the Rest", cex.main = 2)
  text(bp, mhi16, labels = sprintf("%.1f", mhi16), pos = 3, cex = 1.2)
}
# numbers for the write-up
print(round(tapply(TikTokData3$Mental_Health_Index[TikTokData3$Age == 16],
                   TikTokData3$plat[TikTokData3$Age == 16], mean), 2))  # 79.13, 80.58, 86.75
print(table(TikTokData3$plat[TikTokData3$Age == 16]))                   # 99, 72, 12


# =====================================================================================
# R1: simple regression, TikTok users only
# =====================================================================================
R1 <- function() {
  op <- par(mar = c(4.2, 4.2, 2.8, 1), las = 1); on.exit(par(op))
  r <- cor(tk$Daily_Usage_Hours, tk$Mental_Health_Index)
  plot(tk$Daily_Usage_Hours, tk$Mental_Health_Index, pch = 16, cex = 0.5,
       col = adjustcolor("firebrick", 0.35),
       xlab = "Daily hours on TikTok", ylab = "Mental health score",
       main = "TikTok Users: More Time, Worse Mental Health", cex.main = 1.5)
  abline(m1, col = "black", lwd = 2, lty = 2)
  legend("topright", sprintf("r = %.3f", r), bty = "n")
}
cat(sprintf("R1: Mental Health Index = %.3f - %.3f * Hours\n",
            coef(m1)[1], -coef(m1)[2]))
cat(sprintf("R1: r = %.3f\n", cor(tk$Daily_Usage_Hours, tk$Mental_Health_Index)))


# =====================================================================================
# R2: multiple regression, mental health ~ daily hours + sleep + age (all 3 platforms)
# =====================================================================================
cf2 <- coef(m2)
cat(sprintf("R2: Mental Health Index = %.3f + (%.3f)*Hours + %.3f*Sleep + (%.3f)*Age\n",
            cf2[1], cf2[2], cf2[3], cf2[4]))


# course-function cross-check (only runs in the course R+ environment)
if (exists("ulmlr")) {
  M2 <- ulmlr(cbind(TikTokData3$Daily_Usage_Hours, TikTokData3$Sleep_Duration_Hours,
                    TikTokData3$Age), TikTokData3$Mental_Health_Index)
  print(M2$bhat); print(coef(m2))   # compare by eye; the order of bhat may differ
  print(M2$VIF)
}


s2 <- summary(m2)
print(round(s2$coefficients, 4))
print(confint(m2))
cat(sprintf("R2: R-squared = %.3f, adjusted = %.3f\n", s2$r.squared, s2$adj.r.squared))


print(range(TikTokData3$Daily_Usage_Hours))
print(range(TikTokData3$Sleep_Duration_Hours))
print(range(TikTokData3$Age))
print(predict(m2, data.frame(Daily_Usage_Hours = 8, Sleep_Duration_Hours = 5.5, Age = 20)))


R2_plot <- function() {
  op <- par(mar = c(4.2, 4.2, 2.8, 1), las = 1); on.exit(par(op))
  plot(fitted(m2), TikTokData3$Mental_Health_Index, pch = 16, cex = 0.5,
       col = adjustcolor("firebrick", 0.3),
       xlab = "Predicted mental health", ylab = "Actual mental health",
       main = "\nScreentime, Sleep, and Age Predict Mental Health", cex.main = 1.4)
  abline(0, 1, col = "black", lwd = 2, lty = 2)
}


# =====================================================================================
# PART 1 - DISPLAY GRAPHS (run each one on its own, then export at the size you will use)
# =====================================================================================
G1()
G2()
G3()
G4()
R1()
R2_plot()


# =====================================================================================
# PART 2 - HONEST GRAPHS (same data and objects as Part 1)
# =====================================================================================


# =====================================================================================
# G1.1Honest: share of STUDENTS (one pie)
# =====================================================================================
G1.1Honest <- function() {
  op <- par(mar = c(4, 4, 5, 4), xpd = NA); on.exit(par(op))
  slice_cols <- c("firebrick", "grey70", "grey85")
  n_students <- as.numeric(n_counts)
  names(n_students) <- names(n_counts)
  pct_students <- 100 * n_students / sum(n_students)
  lab_students <- sprintf("%s\n%s students\n(%.1f%%)", names(n_students),
                          format(n_students, big.mark = ",", trim = TRUE), pct_students)
  pie(n_students, labels = lab_students, col = slice_cols,
      border = "white", clockwise = TRUE, init.angle = 90, radius = 0.55, cex = 0.85,
      main = "\nShare of\nStudents", cex.main = 1.6)
  mtext(sprintf("Average per student per day:  TikTok %.2f h  |  YouTube %.2f h  |  X %.2f h",
                avg_hours["TikTok"], avg_hours["YouTube"], avg_hours["X"]),
        side = 1, line = 2, cex = 1, font = 2)
}
# =====================================================================================
# G1.2Honest: share of SCREEN HOURS (one pie, the original G1)
# =====================================================================================
G1.2Honest <- function() {
  op <- par(mar = c(4, 4, 5, 4), xpd = NA); on.exit(par(op))
  slice_cols <- c("firebrick", "grey70", "grey85")
  hrs <- as.numeric(tot_hours)
  names(hrs) <- names(tot_hours)
  pct_hours <- 100 * hrs / sum(hrs)
  lab_hours <- sprintf("%s\n%s hrs\n(%.1f%%)", names(hrs),
                       format(round(hrs), big.mark = ",", trim = TRUE), pct_hours)
  pie(hrs, labels = lab_hours, col = slice_cols,
      border = "white", clockwise = TRUE, init.angle = 90, radius = 0.55, cex = 0.85,
      main = "\nShare of Total\nScreen Hours", cex.main = 1.6)
  mtext(sprintf("Average per student per day:  TikTok %.2f h  |  YouTube %.2f h  |  X %.2f h",
                avg_hours["TikTok"], avg_hours["YouTube"], avg_hours["X"]),
        side = 1, line = 2, cex = 1, font = 2)
}
# =====================================================================================
# G2Honest: share of each platform's students in each daily-hours band, axis from 0
# =====================================================================================
G2Honest <- function() {
  op <- par(mar = c(4.2, 5, 5, 1), las = 1); on.exit(par(op))
  band <- cut(TikTokData3$Daily_Usage_Hours, breaks = c(0, 3, 6, 9, Inf), right = FALSE,
              labels = c("Under 3", "3 to 6", "6 to 9", "9+"))
  pct <- 100 * prop.table(table(TikTokData3$plat, band), 1)   # each row sums to 100
  pc  <- c(TikTok = "firebrick", YouTube = "steelblue", X = "darkgreen")
  barplot(as.matrix(pct), beside = TRUE, col = pc, ylim = c(0, 60),
          xlab = "Daily hours on social media",
          ylab = "% of that platform's students",
          main = "\nSame Usage Pattern\nOn Every Platform", cex.main = 1.6)
  legend("topright", names(pc), fill = pc, bty = "n")
}
# numbers for the write-up
print(round(100 * tapply(TikTokData3$Daily_Usage_Hours >= 8, TikTokData3$plat, mean), 1))
print(round(tapply(TikTokData3$Daily_Usage_Hours, TikTokData3$plat, median), 1))
print(sum(TikTokData3$Daily_Usage_Hours[TikTokData3$plat == "TikTok"] >= 8))
# =====================================================================================
# G3Honest: same average sleep numbers, y-axis starts at 0
# =====================================================================================
G3Honest <- function() {
  op <- par(mar = c(4.2, 5, 5, 1), las = 1); on.exit(par(op))
  annual_sleep <- avg_sleep
  bp <- barplot(annual_sleep, col = cols3, ylim = c(0, 8),
                ylab = "Sleep hours per night (per person)",
                main = "\nTikTok Users Sleep About the\nSame as Everyone Else", cex.main = 1.6)
  text(bp, annual_sleep, labels = format(round(annual_sleep, 1.5), big.mark = ","),
       pos = 3, cex = 1)
}
# =====================================================================================
# G4Honest: all ages, all three platforms, average per student, 95% intervals, axis from 0
# =====================================================================================
G4Honest <- function() {
  op <- par(mar = c(4.2, 5, 5, 1), las = 1); on.exit(par(op))
  avg <- tapply(TikTokData3$Mental_Health_Index, TikTokData3$plat, mean)
  n   <- table(TikTokData3$plat)
  half <- sapply(levels(TikTokData3$plat), function(p) {
    x <- TikTokData3$Mental_Health_Index[TikTokData3$plat == p]
    qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x))
  })
  bp <- barplot(avg, col = cols3, ylim = c(0, 100),
                names.arg = sprintf("%s\n(n = %d)", names(avg), n),
                ylab = "Average mental health score per student",
                main = "\nAverage Wellbeing Per Student:\nAll Three Platforms", cex.main = 1.6)
  arrows(bp, avg - half, bp, avg + half, angle = 90, code = 3, length = 0.08, lwd = 2)
  text(bp, avg + half, labels = sprintf("%.2f", avg), pos = 3, cex = 1.2)
}
# =====================================================================================
# R1Honest: the same slope on every platform
# =====================================================================================
R1Honest <- function() {
  op <- par(mar = c(4.2, 4.2, 5, 1), las = 1); on.exit(par(op))
  pc <- c(TikTok = "firebrick", YouTube = "steelblue", X = "darkgreen")
  plot(TikTokData3$Daily_Usage_Hours, TikTokData3$Mental_Health_Index, pch = 16, cex = 0.5,
       col = adjustcolor(pc[as.character(TikTokData3$plat)], 0.3),
       xlab = "Daily hours on social media", ylab = "Mental health score",
       main = "\nThe Same Pattern on\nEvery Platform", cex.main = 1.6)
  for (p in names(pc)) {
    s <- TikTokData3[TikTokData3$plat == p, ]
    abline(lm(Mental_Health_Index ~ Daily_Usage_Hours, data = s), col = pc[p], lwd = 3)
  }
  legend("topright", names(pc), col = pc, lwd = 3, bty = "n")
}
# =====================================================================================
# Per-platform regression slopes (used for the slope values in the Verdict and P Vals)
# =====================================================================================
platform_models <- lapply(levels(TikTokData3$plat), function(p) {
  platform_data <- TikTokData3[TikTokData3$plat == p, ]
  lm(Mental_Health_Index ~ Daily_Usage_Hours, data = platform_data)
})
names(platform_models) <- levels(TikTokData3$plat)


platform_slope_table <- do.call(rbind, lapply(names(platform_models), function(p) {
  model <- platform_models[[p]]
  model_summary <- summary(model)
  data.frame(
    Platform = p,
    Intercept = unname(coef(model)[1]),
    Slope = unname(coef(model)[2]),
    R_squared = model_summary$r.squared,
    Slope_p_value = model_summary$coefficients["Daily_Usage_Hours", "Pr(>|t|)"]
  )
}))
cat("Simple regression results by platform:\n")
print(platform_slope_table, row.names = FALSE, digits = 4)
# =====================================================================================
# R2Honest: what explains mental health? (R-squared)
# =====================================================================================
R2Honest <- function() {
  op <- par(mar = c(6, 5, 5, 1), las = 1); on.exit(par(op))
  d <- TikTokData3
  d$tiktok <- as.numeric(d$plat == "TikTok")
  r2 <- c(summary(lm(Mental_Health_Index ~ tiktok, data = d))$r.squared,
          summary(lm(Mental_Health_Index ~ Daily_Usage_Hours, data = d))$r.squared,
          summary(lm(Mental_Health_Index ~ Daily_Usage_Hours + Sleep_Duration_Hours + Age,
                     data = d))$r.squared,
          summary(lm(Mental_Health_Index ~ Daily_Usage_Hours + Sleep_Duration_Hours + Age + tiktok,
                     data = d))$r.squared)
  bp <- barplot(100 * r2, ylim = c(0, 100), col = c("firebrick", rep("grey70", 3)),
                names.arg = c("Platform\nalone", "Daily hours\nalone",
                              "Hours + sleep\n+ age", "Hours + sleep\n+ age + platform"),
                cex.names = 0.8, ylab = "% of mental health variation explained",
                main = "\nPlatform Explains Almost Nothing;\nHours Explain Most", cex.main = 1.5)
  text(bp, 100 * r2, labels = sprintf("%.2f%%", 100 * r2), pos = 3, cex = 1)
}




# ---- Part 2 display (one at a time) ---------------------------------------------------
G1.1Honest()
G1.2Honest()
G2Honest()
G3Honest()
G4Honest()
R1Honest()
R2Honest()


# =====================================================================================
# PART 3 - THE TRIAL: T1 - T6
# alpha = 0.05 for every test (decided before computing anything).
# Formulas follow the lecture table: estimate, SE, stat = (estimate - claim)/SE,
# critical value, p-value, and the interval estimate +/- crit * SE (one-sided intervals
# as in the lecture table). Functions used: mean, sd, var, cor, sum, length, sqrt, qnorm,
# pnorm, qt, pt, and UL's ulslr for the slope. No built-in test or interval functions.
# Paste this AFTER the D1 section of your script (it uses TikTokData3 and tk from D1).
# Checkpoint values in the comments were computed separately, so your R output should match.
# =====================================================================================
stopifnot(exists("TikTokData3"), exists("tk"))
alpha <- 0.05


yt <- TikTokData3[TikTokData3$plat == "YouTube", ]   # YouTube students
tx <- TikTokData3[TikTokData3$plat == "X", ]         # X (Twitter) students




# =====================================================================================
# T1 - ONE MEAN (T with n - 1 df)
# Claim (N1): "TikTok users spent an average of 5.33 hours a day on their screens."
# H0: mu = 5.33     Ha: mu != 5.33      (two-tailed)
# =====================================================================================
T1 <- function() {
  x      <- tk$Daily_Usage_Hours
  n      <- length(x)
  theta0 <- 5.33
  est    <- mean(x)                          # 5.3310
  se     <- sd(x) / sqrt(n)                  # 0.07646
  stat   <- (est - theta0) / se              # 0.013
  df     <- n - 1                            # 1225
  crit   <- qt(1 - alpha / 2, df)            # 1.9619
  reject_stat <- abs(stat) >= crit           # FALSE
  pval   <- 2 * pt(-abs(stat), df)           # 0.9896
  reject_p <- pval < alpha
  ci     <- c(est - crit * se, est + crit * se)      # (5.181, 5.481)
  reject_ci <- theta0 < ci[1] | theta0 > ci[2]
  cat(sprintf("T1: est = %.4f, SE = %.5f, t = %.3f, df = %d\n", est, se, stat, df))
  cat(sprintf("    crit = +/-%.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.4f -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% CI = (%.4f, %.4f) -> reject: %s\n", ci[1], ci[2], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)   # the three approaches agree
  invisible(list(label = "T1", est = est, stat = stat, p = pval, reject = reject_p))
}
# conditions: histogram of the sample (n = 1226, right-skewed, so rely on the CLT)
T1_cond <- function() {
  h <- hist(tk$Daily_Usage_Hours, breaks = 14, plot = FALSE)
  hist(tk$Daily_Usage_Hours, breaks = 14, col = "grey70", border = "white",
       ylim = c(0, max(h$counts) * 1.15),
       xlab = "Daily hours on TikTok", main = "T1: TikTok Daily Hours")
}




# =====================================================================================
# T2 - ONE PROPORTION (Z)
# Claim (G2, Part 2): "Between 12% and 16% of each platform's students spend 8 or more
# hours a day."  We test TikTok against the 16% ceiling.
# H0: p = 0.16     Ha: p > 0.16      (one-tailed, upper)
# =====================================================================================
T2 <- function() {
  x      <- tk$Daily_Usage_Hours >= 8
  n      <- length(x)                        # 1226
  k      <- sum(x)                           # 195
  theta0 <- 0.16
  est    <- k / n                            # 0.15905
  se     <- sqrt(est * (1 - est) / n)        # 0.010445
  stat   <- (est - theta0) / se              # -0.091
  crit   <- qnorm(1 - alpha)                 # 1.6449
  reject_stat <- stat >= crit                # FALSE
  pval   <- pnorm(stat, lower.tail = FALSE)  # P(Z* >= stat) = 0.536
  reject_p <- pval < alpha
  ci     <- c(est - crit * se, Inf)          # (0.1419, Inf)
  reject_ci <- theta0 < ci[1]
  cat(sprintf("T2: successes = %d of %d, p-hat = %.5f, SE = %.5f, z = %.3f\n", k, n, est, se, stat))
  cat(sprintf("    n*p-hat = %.0f, n*(1-p-hat) = %.0f (both >= 10)\n", n * est, n * (1 - est)))
  cat(sprintf("    crit = %.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.4f -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% interval = (%.4f, Inf) -> reject: %s\n", ci[1], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)
  invisible(list(label = "T2", est = est, stat = stat, p = pval, reject = reject_p))
}




# =====================================================================================
# T3 - ONE SLOPE (T with n - 2 df), simple regression, TikTok users only
# Claim (R1): "If a student stays on the app for 10 hours, they lose over 40 points."
# A slope below -4 points per hour means more than 40 points over 10 hours.
# H0: beta1 = -4     Ha: beta1 < -4      (one-tailed, lower)
# =====================================================================================
T3 <- function() {
  x      <- tk$Daily_Usage_Hours
  y      <- tk$Mental_Health_Index
  n      <- length(x)
  theta0 <- -4
  M      <- ulslr(x, y)                      # course function: slope and SSE
  est    <- M$slope                          # -4.2605
  sse    <- M$SSE                            # 54901.78
  s_e    <- sqrt(sse / (n - 2))              # 6.6973
  se     <- s_e / sqrt(sum((x - mean(x))^2)) # 0.07147
  stat   <- (est - theta0) / se              # -3.645
  df     <- n - 2                            # 1224
  crit   <- qt(1 - alpha, df)                # 1.6461
  reject_stat <- stat <= -crit               # TRUE
  pval   <- pt(stat, df)                     # P(T* <= stat) = 0.00014
  reject_p <- pval < alpha
  ci     <- c(-Inf, est + crit * se)         # (-Inf, -4.143)
  reject_ci <- theta0 > ci[2]
  cat(sprintf("T3: slope = %.4f, s_e = %.4f, SE = %.5f, t = %.3f, df = %d\n", est, s_e, se, stat, df))
  cat(sprintf("    crit = -%.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.5f -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% interval = (-Inf, %.4f) -> reject: %s\n", ci[2], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)
  invisible(list(label = "T3", est = est, stat = stat, p = pval, reject = reject_p))
}
# conditions: scatterplot (linearity) and residuals vs x (constant spread)
T3_cond <- function() {
  op <- par(mfrow = c(1, 2)); on.exit(par(op))
  x <- tk$Daily_Usage_Hours; y <- tk$Mental_Health_Index
  M <- ulslr(x, y)
  plot(x, y, pch = 16, cex = 0.5, col = adjustcolor("firebrick", 0.35),
       xlab = "Daily hours on TikTok", ylab = "Mental health score", main = "T3: Scatterplot")
  abline(M$intercept, M$slope, lwd = 2, lty = 2)
  res <- y - (M$intercept + M$slope * x)
  plot(x, res, pch = 16, cex = 0.5, col = adjustcolor("firebrick", 0.35),
       xlab = "Daily hours on TikTok", ylab = "Residual", main = "T3: Residuals")
  abline(h = 0, lwd = 2, lty = 2)
}




# =====================================================================================
# T4 - ONE CORRELATION (Z), TikTok users only
# Claim (R1): "We found a massive negative correlation of r = -0.862."
# We define "massive" as a population correlation stronger than -0.8 (set before testing).
# H0: rho = -0.8     Ha: rho < -0.8      (one-tailed, lower)
# =====================================================================================
T4 <- function() {
  x      <- tk$Daily_Usage_Hours
  y      <- tk$Mental_Health_Index
  n      <- length(x)
  theta0 <- -0.8
  est    <- cor(x, y)                        # -0.86244
  se     <- (1 - est^2) / sqrt(n)            # 0.00732
  stat   <- (est - theta0) / se              # -8.533
  crit   <- qnorm(1 - alpha)                 # 1.6449
  reject_stat <- stat <= -crit               # TRUE
  pval   <- pnorm(stat)                      # P(Z* <= stat), essentially 0
  reject_p <- pval < alpha
  ci     <- c(-Inf, est + crit * se)         # (-Inf, -0.8504)
  reject_ci <- theta0 > ci[2]
  cat(sprintf("T4: r = %.5f, SE = %.5f, z = %.3f\n", est, se, stat))
  cat(sprintf("    crit = -%.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.3g -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% interval = (-Inf, %.4f) -> reject: %s\n", ci[2], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)
  invisible(list(label = "T4", est = est, stat = stat, p = pval, reject = reject_p))
}




# =====================================================================================
# T5 - TWO MEANS (Welch T), TikTok minus X
# Claim (N3): "TikTok users get the least sleep... 47 fewer hours of sleep each year
# than Twitter users."
# H0: mu_TikTok - mu_X = 0     Ha: mu_TikTok - mu_X < 0      (one-tailed, lower)
# =====================================================================================
T5 <- function() {
  x1 <- tk$Sleep_Duration_Hours;  n1 <- length(x1)     # 1226
  x2 <- tx$Sleep_Duration_Hours;  n2 <- length(x2)     # 206
  theta0 <- 0
  est  <- mean(x1) - mean(x2)                          # -0.13004
  v1   <- var(x1) / n1
  v2   <- var(x2) / n2
  se   <- sqrt(v1 + v2)                                # 0.08687
  stat <- (est - theta0) / se                          # -1.497
  nu   <- (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))   # 285.58 (Welch df)
  crit <- qt(1 - alpha, nu)                            # 1.6502
  reject_stat <- stat <= -crit                         # FALSE
  pval <- pt(stat, nu)                                 # P(T* <= stat) = 0.0678
  reject_p <- pval < alpha
  ci   <- c(-Inf, est + crit * se)                     # (-Inf, 0.0133)
  reject_ci <- theta0 > ci[2]
  cat(sprintf("T5: diff = %.5f, SE = %.5f, t = %.3f, nu = %.2f\n", est, se, stat, nu))
  cat(sprintf("    crit = -%.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.4f -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% interval = (-Inf, %.4f) -> reject: %s\n", ci[2], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)
  invisible(list(label = "T5", est = est, stat = stat, p = pval, reject = reject_p))
}
# ---- T5 Conditions (Independent Y-Axes for Different Sample Sizes) ----
T5_cond <- function() {
  op <- par(mfrow = c(1, 2), mar = c(4.2, 4.2, 3, 1), las = 1)
  on.exit(par(op))

  # Calculate each group's tallest bar separately
  h_tk <- hist(tk$Sleep_Duration_Hours, plot = FALSE)
  h_tx <- hist(tx$Sleep_Duration_Hours, plot = FALSE)

  # Plot TikTok with its own 20% top buffer
  hist(tk$Sleep_Duration_Hours, col = "firebrick", border = "white",
       ylim = c(0, max(h_tk$counts) * 1.2),
       xlab = "Sleep hours", main = "T5: TikTok (n = 1226)")

  # Plot X (Twitter) with its own 20% top buffer
  hist(tx$Sleep_Duration_Hours, col = "grey70", border = "white",
       ylim = c(0, max(h_tx$counts) * 1.2),
       xlab = "Sleep hours", main = "T5: X (n = 206)")
}


# =====================================================================================
# T6 - TWO PROPORTIONS (Z), TikTok minus YouTube
# Claim (G2): TikTok has a "heavy-use problem that other apps don't" (Part 1), while
# Part 2 says every platform has a similar share of students at 8+ hours a day.
# H0: p_TikTok - p_YouTube = 0     Ha: p_TikTok - p_YouTube != 0      (two-tailed)
# =====================================================================================
T6 <- function() {
  x1 <- tk$Daily_Usage_Hours >= 8;  n1 <- length(x1);  k1 <- sum(x1)   # 195 of 1226
  x2 <- yt$Daily_Usage_Hours >= 8;  n2 <- length(x2);  k2 <- sum(x2)   # 104 of 818
  theta0 <- 0
  p1   <- k1 / n1                                      # 0.15905
  p2   <- k2 / n2                                      # 0.12714
  est  <- p1 - p2                                      # 0.03191
  se   <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)   # 0.01564
  stat <- (est - theta0) / se                          # 2.040
  crit <- qnorm(1 - alpha / 2)                         # 1.9600
  reject_stat <- abs(stat) >= crit                     # TRUE
  pval <- 2 * pnorm(-abs(stat))                        # 0.0414
  reject_p <- pval < alpha
  ci   <- c(est - crit * se, est + crit * se)          # (0.0013, 0.0626)
  reject_ci <- theta0 < ci[1] | theta0 > ci[2]
  cat(sprintf("T6: p1 = %.5f (%d/%d), p2 = %.5f (%d/%d), diff = %.5f\n", p1, k1, n1, p2, k2, n2, est))
  cat(sprintf("    SE = %.5f, z = %.3f\n", se, stat))
  cat(sprintf("    successes/failures: %.0f/%.0f and %.0f/%.0f (all >= 10)\n",
              n1 * p1, n1 * (1 - p1), n2 * p2, n2 * (1 - p2)))
  cat(sprintf("    crit = +/-%.4f -> reject: %s\n", crit, reject_stat))
  cat(sprintf("    p = %.4f -> reject: %s\n", pval, reject_p))
  cat(sprintf("    95%% CI = (%.4f, %.4f) -> reject: %s\n", ci[1], ci[2], reject_ci))
  stopifnot(reject_stat == reject_p, reject_p == reject_ci)
  invisible(list(label = "T6", est = est, stat = stat, p = pval, reject = reject_p))
}




# conditions (T2): successes and failures, both need to be at least 10
T2_cond <- function() {
  op <- par(mar = c(4.2, 4.5, 3, 1), las = 1); on.exit(par(op))
  n   <- length(tk$Daily_Usage_Hours)
  k   <- sum(tk$Daily_Usage_Hours >= 8)
  cnt <- c("8+ hours\n(successes)" = k, "Under 8 hours\n(failures)" = n - k)

  # Increased multiplier from 1.15 to 1.25 for more vertical headroom
  bp  <- barplot(cnt, col = c("firebrick", "grey70"), ylim = c(0, 1.25 * max(cnt)),
                 ylab = "Number of TikTok students",
                 main = "T2: Successes and Failures (n = 1,226)")
  text(bp, cnt, labels = cnt, pos = 3)
}


# conditions (T4): the relationship should look roughly linear, with no extreme outliers
T4_cond <- function() {
  op <- par(mar = c(4.2, 4.2, 3, 1), las = 1); on.exit(par(op))
  x <- tk$Daily_Usage_Hours
  y <- tk$Mental_Health_Index
  plot(x, y, pch = 16, cex = 0.5, col = adjustcolor("firebrick", 0.35),
       xlab = "Daily hours on TikTok", ylab = "Mental health score",
       main = "T4: Hours and Mental Health (TikTok Users)")
  legend("topright", sprintf("r = %.3f", cor(x, y)), bty = "n")
}


# conditions (T6): successes and failures in both groups, both need to be at least 10
T6_cond <- function() {
  op <- par(mar = c(4.2, 4.5, 3, 1), las = 1); on.exit(par(op))
  k <- c(TikTok = sum(tk$Daily_Usage_Hours >= 8), YouTube = sum(yt$Daily_Usage_Hours >= 8))
  n <- c(TikTok = nrow(tk), YouTube = nrow(yt))
  p <- 100 * k / n
  bp <- barplot(p, col = c("firebrick", "grey70"), ylim = c(0, 25),
                ylab = "% spending 8+ hours a day",
                main = "T6: Share of Students at 8+ Hours")
  text(bp, p, labels = sprintf("%.1f%%\n(%d of %d)", p, k, n), pos = 3, cex = 0.9)
}




# =====================================================================================
# RUN ALL SIX AND SUMMARIZE (for the Part 3 verdict)
# =====================================================================================
res <- lapply(list(T1, T2, T3, T4, T5, T6), function(f) f())
part3_table <- data.frame(
  Test      = sapply(res, function(r) r$label),
  Estimate  = round(sapply(res, function(r) r$est), 4),
  Statistic = round(sapply(res, function(r) r$stat), 3),
  P_value   = signif(sapply(res, function(r) r$p), 3),
  Reject_H0 = sapply(res, function(r) r$reject)
)
print(part3_table)


# Condition plots running right hehe yo, hi prof moore!!!!!!!!!!!
T1_cond()
T2_cond()
T3_cond()
T4_cond()
T5_cond()
T6_cond()
