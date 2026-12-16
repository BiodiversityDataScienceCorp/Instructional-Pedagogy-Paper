# Test for differences in implementation rates
# Jeff Oliver
# jcoliver@arizona.edu
# 2026-12-16

library(dplyr)

# Test for differences between domains for implementation rates
implementation <- read.csv(file = "data/implementation-data.csv")

# Exclude humanities from analysis; too few observations
imp_lm <- glm(Implement ~ Domain, family = binomial(link = "logit"), 
              data = implementation %>%
                filter(Domain != "Humanities"))

summary(imp_lm)

# Make a little table about implementation rates
imp_table <- implementation %>%
  select(Domain, Implement) %>%
  # group_by(Domain) %>%
  # mutate(domain_count = n()) %>%
  group_by(Domain, Implement) %>%
  summarize(imp_count = n(), .groups = "drop_last") %>%
  ungroup() %>%
  group_by(Domain) %>%
  mutate(imp_rate = imp_count/sum(imp_count))
imp_table
