# DESCRIBE THE WEIGHTS
# Next we could look at how similar the weights actually are. 
# Fn to collect summary stats and place in df with shortname col for graph 
# Also make a wide and long version of each. 
describe <- function(df) {
  deswide <- as.data.frame(t(sapply(df, function(x) {
    # collect summary stat for each col (df is a list of cols effectively)
    c(mean  = mean(x),
      median = median(x),
      sd    = sd(x),
      min   = min(x),
      max   = max(x),
      range = diff(range(x)))
  })))
  # rownames to cols, one full and one shortened
  deswide$shortname <- substr(rownames(deswide), 1, 12)
  deswide$fullname <- rownames(deswide)
  
  # make a wide set
  deslong <- pivot_longer(data = deswide,
                          cols = names(deswide[1:6]),
                          names_to = "stat",
                          values_to = "value")
  
  list(wide = deswide, long = deslong)
}

# Calc summaries of distributions of weights:
des_between <- describe(svy_between_weights)
des_within_prov <- describe(svy_within_prov_weights)
des_within_regu <- describe(svy_within_regu_weights)
des_within_cult <- describe(svy_within_cult_weights)  

# View the wide summaries
des_between$wide[1:6]
des_within_prov$wide[1:6]
des_within_regu$wide[1:6]
des_within_cult$wide[1:6]
# Not much to report at this point other than there is variation.

# Chek long spec:
des_between$long

# Make some graphs
ggplot(des_between$wide, aes(x = fullname)) +
  geom_linerange(aes(ymin = mean - 1.96 * sd,
                     ymax = mean + 1.96 * sd,
                     linetype = "Mean ± 1.96 SD"),
                 colour = "forestgreen") +
  geom_point(aes(y = mean, shape = "Mean"), colour = "forestgreen", size = 5) +
  geom_point(aes(y = median, shape = "Median"), colour = "forestgreen", size = 5) + 
  scale_shape_manual(name = NULL, values = c("Mean" = 16, "Median" = 1)) +
  scale_linetype_manual(name = NULL, values = c("Mean ± 1.96 SD" = "solid")) +
  labs(
    x = "Service Type", 
    y = "Weight Score", 
    title = "Variation Within FORTH2O Expert Weights - Service Types"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")
# Hm after making it long this was easier to do in wide...

ggplot(des_within_prov$wide, aes(x = fullname)) +
  geom_linerange(aes(ymin = mean - 1.96 * sd,
                     ymax = mean + 1.96 * sd,
                     linetype = "Mean ± 1.96 SD"),
                 colour = "forestgreen") +
  geom_point(aes(y = mean, shape = "Mean"), colour = "forestgreen", size = 5) +
  geom_point(aes(y = median, shape = "Median"), colour = "forestgreen", size = 5) + 
  scale_shape_manual(name = NULL, values = c("Mean" = 16, "Median" = 1)) +
  scale_linetype_manual(name = NULL, values = c("Mean ± 1.96 SD" = "solid")) +
  labs(
    x = "Service", 
    y = "Weight Score", 
    title = "Variation Within FORTH2O Expert Weights - Provisioning Services"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

ggplot(des_within_regu$wide, aes(x = fullname)) +
  geom_linerange(aes(ymin = mean - 1.96 * sd,
                     ymax = mean + 1.96 * sd,
                     linetype = "Mean ± 1.96 SD"),
                 colour = "forestgreen") +
  geom_point(aes(y = mean, shape = "Mean"), colour = "forestgreen", size = 5) +
  geom_point(aes(y = median, shape = "Median"), colour = "forestgreen", size = 5) +
  scale_shape_manual(name = NULL, values = c("Mean" = 16, "Median" = 1)) +
  scale_linetype_manual(name = NULL, values = c("Mean ± 1.96 SD" = "solid")) +
  labs(
    x = "Service", 
    y = "Weight Score", 
    title = "Variation Within FORTH2O Expert Weights - Regulation & Maintenance Services"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

ggplot(des_within_cult$wide, aes(x = fullname)) +
  geom_linerange(aes(ymin = mean - 1.96 * sd,
                     ymax = mean + 1.96 * sd,
                     linetype = "Mean ± 1.96 SD"),
                 colour = "forestgreen") +
  geom_point(aes(y = mean, shape = "Mean"), colour = "forestgreen", size = 5) +
  geom_point(aes(y = median, shape = "Median"), colour = "forestgreen", size = 5) +
  scale_shape_manual(name = NULL, values = c("Mean" = 16, "Median" = 1)) +
  scale_linetype_manual(name = NULL, values = c("Mean ± 1.96 SD" = "solid")) +
  labs(
    x = "Service", 
    y = "Weight Score", 
    title = "Variation Within FORTH2O Expert Weights - Cultural Services"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")

# Medians tend to be high than means. I think this probably suggests 
# at least some people are cautious about down-weighting any items, and 
# instead tend towards leaving them at 20. 


## SEPARATE BY SAMPLE GROUP
