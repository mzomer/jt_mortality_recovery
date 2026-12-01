# 17_severity_survival_glmm.R — does burn severity (RBR) predict Joshua
# tree mortality? Accepted Inside plots, fire as a random effect.

library(here)
library(dplyr)
library(lme4)
library(ggeffects)
library(DHARMa)
library(glmmTMB)
library(ggplot2)

plots <- read.csv(here("output", "consensus", "jt_plots_final_2026-11-30.csv"))
severity <- read.csv(here("output", "fire_severity", "site_severity.csv"))

d <- plots %>%
  filter(status == "Accepted", location == "Inside", pre_fire > 0) %>%
  inner_join(filter(severity, sensor == "Landsat"), by = c("plot_id" = "site_id")) %>%
  filter(post_fire <= pre_fire)   # drops 1 plot whose agreed post count > pre

# Proportion dead = (pre - post) / pre, weighted by the pre-fire count
m <- glmer((pre_fire - post_fire) / pre_fire ~ rbr + (1 | fire),
           weights = pre_fire, family = binomial, data = d)
summary(m)

# Residual check, simulated with the fitted fire effects (re.form = NULL).
# The default simulates new fire effects, which makes a false downward
# trend in residual vs. predicted when fires differ a lot.
res <- DHARMa::simulateResiduals(m, re.form = NULL)
plot(res)
testDispersion(res)

# Raw points: each plot's proportion of trees dead
raw_points <- geom_point(data = d, aes(x = rbr, y = (pre_fire - post_fire) / pre_fire),
                         inherit.aes = FALSE, alpha = 0.5)

plot(ggpredict(m, terms = "rbr [all]")) + raw_points

#betabinomial GLMM, with the response as a two-column matrix of successes and failures
m_beta <- glmmTMB(cbind(pre_fire - post_fire, post_fire) ~ rbr + (1 | fire),
             family = betabinomial, data = d)
summary(m_beta)

#residuals
# glmmTMB ignores re.form; this makes it simulate with the fitted fire effects
glmmTMB::set_simcodes(m_beta$obj, val = "fix")
res_beta <- simulateResiduals(m_beta)
plot(res_beta)
testDispersion(res_beta)

plot(ggpredict(m_beta, terms = "rbr [all]")) + raw_points



# Beta-binomial without johnson_2024_inside_05 (post-fire counts 6 / 0 / 6:
# the only high-severity plot where every tree survived)
d_withoutoutlier <- filter(d, plot_id != "johnson_2024_inside_05")

m_beta2 <- glmmTMB(cbind(pre_fire - post_fire, post_fire) ~ rbr + (1 | fire),
                   family = betabinomial, data = d_withoutoutlier)
summary(m_beta2)

# glmmTMB ignores re.form; this makes it simulate with the fitted fire effects
glmmTMB::set_simcodes(m_beta2$obj, val = "fix")
res_beta2 <- simulateResiduals(m_beta2)
plot(res_beta2)
testDispersion(res_beta2)

plot(ggpredict(m_beta2, terms = "rbr [all]")) +
  geom_point(data = d_withoutoutlier, aes(x = rbr, y = (pre_fire - post_fire) / pre_fire),
             inherit.aes = FALSE, alpha = 0.5)


# Figure to share: beta-binomial (all plots) ----

p_share <- plot(ggpredict(m_beta, terms = "rbr [all]")) +
  geom_point(data = d, aes(x = rbr, y = (pre_fire - post_fire) / pre_fire),
             inherit.aes = FALSE, alpha = 0.5) +
  labs(x = "Burn severity (RBR)", y = "Joshua tree mortality", title = NULL)
p_share

ggsave(here("output", "fire_severity", "mortality_vs_rbr_betabinomial.png"),
       p_share, width = 7, height = 5, dpi = 300)
