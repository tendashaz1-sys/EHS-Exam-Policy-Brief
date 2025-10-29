# ================================
# Kenya BIA Lorenz/Concentration Curves (2003 vs 2007)
# Requires: ggplot2
# ================================
# install.packages("ggplot2") # uncomment if needed
library(ggplot2)

# ---- 1) Input data: shares of total benefits by income quintile (Q1..Q5) ----
# Public PHC
pub_phc_2003 <- c(25.4, 21.6, 18.4, 20.8, 13.8)
pub_phc_2007 <- c(25.7, 25.7, 20.5, 16.2, 12.0)

# Public Hospital Outpatient
pub_hopd_2003 <- c(13.4, 15.7, 15.5, 26.4, 29.0)
pub_hopd_2007 <- c(11.5,  9.9, 20.2, 25.5, 32.9)

# Private-for-profit Hospital Inpatient
pfp_hipd_2003 <- c(13.0, 13.1, 10.2, 28.5, 35.3)
pfp_hipd_2007 <- c(11.0,  7.2, 21.4, 14.9, 45.5)

# ---- 2) Helpers ----
# Convert quintile shares (%) to Lorenz-style cumulative data.frame
lorenz_from_quintiles <- function(shares, label) {
  shares <- as.numeric(shares) / 100
  cum_benefit <- c(0, cumsum(shares))
  cum_pop <- seq(0, 1, length.out = length(cum_benefit))
  data.frame(cum_pop, cum_benefit, year = label)
}

# Concentration Index from grouped Lorenz curve (equal pop groups)
# CI = 1 - 2 * area under concentration curve
ci_from_quintiles <- function(shares) {
  y <- c(0, cumsum(shares)/100)      # cumulative benefit
  x <- seq(0, 1, length.out = length(y)) # cumulative population
  area <- sum( (y[-1] + y[-length(y)]) * diff(x) / 2 )
  1 - 2*area
}

# Plot function (ggplot2)
plot_lorenz <- function(df, title) {
  ggplot(df, aes(x = cum_pop, y = cum_benefit, color = year)) +
    geom_line(size = 1.2) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    scale_x_continuous(labels = scales::percent) +
    scale_y_continuous(labels = scales::percent) +
    labs(x = "Cumulative population (poorest → richest)",
         y = "Cumulative share of benefits",
         title = title, color = "Year") +
    theme_minimal(base_size = 12)
}

# ---- 3) Build curves + CIs and plot for each service ----

# A) Public PHC
phc03 <- lorenz_from_quintiles(pub_phc_2003, "2003")
phc07 <- lorenz_from_quintiles(pub_phc_2007, "2007")
phc_df <- rbind(phc03, phc07)
cat("Public PHC CI (computed): 2003 =", round(ci_from_quintiles(pub_phc_2003), 3),
    ", 2007 =", round(ci_from_quintiles(pub_phc_2007), 3), "\n")
print(plot_lorenz(phc_df, "Concentration (Lorenz) Curve – Public PHC (2003 vs 2007)"))

# B) Public Hospital Outpatient
hopd03 <- lorenz_from_quintiles(pub_hopd_2003, "2003")
hopd07 <- lorenz_from_quintiles(pub_hopd_2007, "2007")
hopd_df <- rbind(hopd03, hopd07)
cat("Public Hospital Outpatient CI (computed): 2003 =", round(ci_from_quintiles(pub_hopd_2003), 3),
    ", 2007 =", round(ci_from_quintiles(pub_hopd_2007), 3), "\n")
print(plot_lorenz(hopd_df, "Concentration (Lorenz) Curve – Public Hospital Outpatient (2003 vs 2007)"))

# C) Private-for-profit Hospital Inpatient
hipd03 <- lorenz_from_quintiles(pfp_hipd_2003, "2003")
hipd07 <- lorenz_from_quintiles(pfp_hipd_2007, "2007")
hipd_df <- rbind(hipd03, hipd07)
cat("Private Hospital Inpatient (PFP) CI (computed): 2003 =", round(ci_from_quintiles(pfp_hipd_2003), 3),
    ", 2007 =", round(ci_from_quintiles(pfp_hipd_2007), 3), "\n")
print(plot_lorenz(hipd_df, "Concentration (Lorenz) Curve – Private Hospital Inpatient (2003 vs 2007)"))

# ---- 4) (Optional) Save PNGs ----
# ggsave("lorenz_public_phc.png", plot = last_plot(), width = 7, height = 5, dpi = 300)
# To save earlier plots, assign them to variables and pass to ggsave.