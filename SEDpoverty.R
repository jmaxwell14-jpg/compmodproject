library(readxl)
library(ggplot2)
library(gganimate)
library(gifski)

raw <- read_excel("C:/Users/Owner/Documents/RProjects/SMIkids.xlsx")
sheet_name <- "Table002 (Page 2)"


stopifnot(ncol(raw) == 6)
names(raw) <- c(
  "State", "Child_poverty_pct", "SED_group",
  "LOF50_lower", "LOF50_upper", "Sum"
)


dat <- as.data.frame(raw)
dat$State <- trimws(as.character(dat$State))
numeric_vars <- c(
   "Child_poverty_pct",
  "LOF50_lower", "LOF50_upper", "Sum"
)
for (v in numeric_vars) {
  dat[[v]] <- as.numeric(gsub(",", "", as.character(dat[[v]])))
}

dat$SED_group <- factor(trimws(as.character(dat$SED_group)),
                        levels = c("Low", "Mid", "High"))


dat <- subset(dat, !is.na(State) & State != "State" & State != "U.S. Total")
dat <- droplevels(dat)


stopifnot(nrow(dat) == 51)
stopifnot(!anyNA(dat[, c( "Child_poverty_pct", "SED_group", "Sum")]))
cat("\nNumber of jurisdictions:", nrow(dat), "\n")
cat("\nMissing values by variable:\n")
print(colSums(is.na(dat)))


cat("\nDescriptive statistics:\n")
print(summary(dat[, c("Child_poverty_pct",
                      "LOF50_lower", "LOF50_upper",
                      "Sum")]))


analysis_vars <- dat[, c("Child_poverty_pct")]
Z <- scale(analysis_vars)

cat("\nPearson correlation (raw population and poverty):\n")
print(cor(dat[, c("Child_poverty_pct", "Sum")],
          use = "complete.obs"))



p_pca <- ggplot(pca_scores, aes(PC1, PC2, color = SED_group, label = State)) +
  geom_hline(yintercept = 0, color = "grey85") +
  geom_vline(xintercept = 0, color = "grey85") +
  geom_point(size = 2.8) +
  labs(title = "PCA of state youth population and child poverty",
       x = paste0("PC1 (", round(100 * pca_var[1], 1), "% variance)"),
       y = paste0("PC2 (", round(100 * pca_var[2], 1), "% variance)"),
       color = "SED poverty group") +
  theme_minimal()
print(p_pca)


fit_manova <- manova(cbind(Child_poverty_pct, Sum) ~ SED_group,
                     data = dat)
cat("\nMANOVA (Wilks' Lambda):\n")
print(summary(fit_manova, test = "Wilks"))
cat("\nFollow-up univariate ANOVAs:\n")
print(summary.aov(fit_manova))
cat("\nGroup means:\n")
print(aggregate(cbind(Child_poverty_pct, Sum) ~ SED_group,
                data = dat, FUN = mean))

ggplot(dat, aes(x = Sum,
                y = Child_poverty_pct,
                color = SED_group)) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) + 
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Child Poverty vs. SED Poverty Group",
    x = "Number of Children with SED",
    y = "Child Poverty (%)",
    color = "SED Poverty Group"
  ) +
  theme_minimal()

p <- ggplot(dat, aes(x = Sum,
                     y = Child_poverty_pct,
                     color = SED_group)) +
  geom_smooth(method = "lm",
              se = FALSE,
              linewidth = 1.2) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Child Poverty Trends by SED Poverty Group",
    subtitle = "SED Group: {closest_state}",
    x = "Number of Children with SED",
    y = "Child Poverty (%)",
    color = "SED Poverty Group"
  ) +
  theme_minimal() +
  transition_states(
    SED_group,
    transition_length = 2,
    state_length = 2
  )

animated_graph <- animate(
  p,
  nframes = 90,
  fps = 10,
  width = 900,
  height = 600,
  renderer = gifski_renderer()
)
anim_save("SEDpoverty2.gif", animated_graph)

write.csv(dat, "SMIkids_multivariate_results.csv", row.names = FALSE)

