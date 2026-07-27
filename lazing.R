lazing_scans<-read.csv("C:/Users/kinyonga/Desktop/All Mongoose Files/Uganda May 2025/data collection/lazing for analysis.csv",header=T,stringsAsFactors=F)
summary(lazing_scans)


# what's the aim here?
# remove rows which are NA
# summarise by date, indiv
# get total number of scans (opps), total number of lazing = 1 (successes)
# get proportion of scans, get fails


library(tidyverse)

lazing <- lazing_scans %>%
  group_by(indiv, daten) %>%
  summarise(
    treatment    = first(treatment),
    fed          = first(fed),
    total.lazing = sum(lazing == 1,  na.rm = TRUE),
    total.scans  = n_distinct(scan), 
                               .groups = "drop") %>%
  mutate(prop.scans.lazed = total.lazing / total.scans,
         total.not.lazing = total.scans - total.lazing) %>%
  ungroup() 

# check
lazing %>%
  filter(treatment == "control" & fed == 1)

# add life history info
lazing.lh <- eggs_cleaning_lh_eggs %>%
  group_by(indiv) %>%
  summarise(age = first(age), 
            age_scaled = first(age_scaled),
            sex = first(sex),
            baseline.engagement = mean(baseline_engagement)) # baseline_engagement = cleaning when eggs = no

lazing <- lazing %>%
  left_join(lazing.lh, by = c("indiv"))

# GLMM looking at whether lazing depends on eggs
lazing_model <- glmmTMB(cbind(total.lazing, total.not.lazing) ~ fed + treatment +
            age_scaled + sex + (1 | indiv), 
            family = binomial,
            data = lazing) 
summary(lazing_model) 
# no effect of being fed on lazing
# slightly more likely to laze if male
# no effect of age 

lazing_model2_slope <- glmmTMB(cbind(total.lazing, total.not.lazing) ~ fed + baseline.engagement +
                                 age_scaled + sex + (1 + fed | indiv), 
                               family = binomial,
                               data = lazing) 
summary(lazing_model2_slope)

# if being fed had no effect on lazing...
# if high cleaner, eggs, decrease cleaning, no change in lazing, then more foraging?
# if low cleaner, eggs, increase cleaning, no change in lazing, then less foraging - fine


# expect baseline cleaning (eggs = no) to be correlated with lazing when eggs = yes
# (because baseline cleaning inversely correlated with cleaning when eggs = yes)
lazing_eggs_yes <- lazing %>%
  filter(fed == 1)

cor.test(lazing_eggs_yes$baseline.engagement, lazing_eggs_yes$prop.scans.lazed)


#### ------------------------------------------------- ###
# Anthropic's claude 16/07/2026


# baseline cleaning intercepts (already have this from clean_engage)
cleaning_re <- ranef(clean_engage)$cond$indiv
cleaning_re$indiv <- rownames(cleaning_re)
names(cleaning_re)[names(cleaning_re) == "(Intercept)"] <- "baseline_cleaning"
cleaning_re <- cleaning_re[, c("indiv", "baseline_cleaning")]

# baseline lazing intercepts (from lazing_model2_slope)
lazing_re <- ranef(lazing_model2_slope)$cond$indiv
lazing_re$indiv <- rownames(lazing_re)
names(lazing_re)[names(lazing_re) == "(Intercept)"] <- "baseline_lazing"
lazing_re <- lazing_re[, c("indiv", "baseline_lazing")]

# merge
baseline_compare <- merge(cleaning_re, lazing_re, by = "indiv")

# add sex for colouring
baseline_compare <- merge(baseline_compare,
                          unique(merged4[, c("indiv", "sex")]),
                          by = "indiv")

cor.test(baseline_compare$baseline_cleaning, baseline_compare$baseline_lazing)

ggplot(baseline_compare, aes(x = baseline_cleaning, y = baseline_lazing,
                             colour = sex, label = indiv)) +
  geom_point(size = 3) +
  geom_text(hjust = -0.2, size = 3) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey20") +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.5) +
  scale_colour_manual(values = c("F" = "deeppink2", "M" = "dodgerblue3")) +
  labs(x = "Individual baseline cleaning tendency (log-odds)",
       y = "Individual baseline lazing tendency (log-odds)",
       colour = "Sex") +
  theme_minimal(base_size = 12)


raw_baseline_compare <- merged4 %>%
  filter(fed_y_n == "no") %>%
  group_by(indiv) %>%
  summarise(
    baseline_engagement_raw = mean(engagement),
    .groups = "drop"
  ) %>%
  left_join(
    lazing %>% filter(fed == 1) %>%
      group_by(indiv) %>%
      summarise(baseline_lazing_raw = mean(prop.scans.lazed), .groups = "drop"),
    by = "indiv"
  )




#### ------------------------------------------------- ###

# Calculate individual engagement rates by fed_y_n
lazing_by_fed <- lazing %>%
  group_by(indiv, fed, sex) %>%
  summarise(
    lazing_rate = sum(total.lazing) / (sum(total.lazing) + sum(total.not.lazing)),
    n_obs = n(),
    .groups = 'drop'
  )

# plot: Faceted by individual
ggplot(lazing_by_fed, aes(x = fed, y = lazing_rate, fill = sex)) +
  geom_col() +
  facet_wrap(~indiv, ncol = 8) +
  labs(title = "Individual Lazing by Feeding Status",
       x = "Fed?",
       y = "Lazing Rate") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


####################################################################3
