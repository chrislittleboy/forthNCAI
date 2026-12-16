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

# Medians tend to be high than means. I think this will prob happen if
# at least some people are cautious about down-weighting any items, and 
# instead tend towards leaving them at 20. Some Bill Gateses in the room. 


## ANALYSIS BY WHO ANSWERED
# The reality is with only 10 responses this will be simple and descriptive. 
# Two sample groups are represented here. The group marked "der" contains 
# people targeted by us for their expected expertise - there is only one. 
# That person's opinion could make an interesting comparison point. 
# Others were reached through our wide mailing list to academics and partners. 

# The known-targeted local expert (who wrote nothing in the expertise field,
# so we just know they were someone a senior colleague recommended we don't 
# miss):
expert_within_weights <- list(
  full_within_prov_weights,
  full_within_regu_weights,
  full_within_cult_weights
) |>
  lapply(function(df) df |>
           filter(sample_group == "der") |>
           select(-any_of(keeplist)))

# Get the right names on them and make sure they are lists:
expert_within_weights <- Map(
  function(df, template) setNames(as.list(df), names(template)),
  expert_within_weights,
  ns_within_importance_scores
) |>
  setNames(names(ns_within_importance_scores))  

# Between weights need to be a named list:
expert_between_weights <- as.list(expert_between_weights)

# Run the index with three sets of weights. 
# Function to run it with varying pair of weight sets:
run_ncai <- function(between, within) {
  get_ncai(habitat_extent = ns_habitat_extent,
           ci_scores = ns_ci_scores,
           habitats_label_tree = ns_habitats_label_tree,
           es_label_tree = ns_es_label_tree,
           year_list = ns_year_list,
           provision_per_unit_scores = ns_provision_per_unit_scores,
           between_importance_scores = between,
           within_importance_scores = within,
           ci_relevance_matrices = ns_ci_relevance_matrices,
           indicator_directory = ns_indicator_directory) |>
    tibble::rownames_to_column("year") |>
    mutate(year = as.integer(year))
}

# Pass them in:
results <- Map(
  run_ncai,
  between = list(orig   = ns_between_importance_scores,
                 f2o    = f2o_mean_between,
                 expert = expert_between_weights),
  within  = list(ns_within_importance_scores,
                 f2o_mean_within,
                 expert_within_weights)
)

# Join together:
both <- bind_rows(orig = results$orig, 
                  meanf2o = results$f2o, 
                  expert = results$expert, 
                  .id = "series")

# Plot
ggplot(both, aes(x = year, y = smoothed_index, colour = series)) +
  geom_line() +
  labs(title = "Smoothed Index: Original, Mean of F2O, Highly Self-Rated Expert")
# The expert's weights are closer to the F2O sample than the original.
# All following mainly the same trend. There is a little bit of deviation in the 
# last few years.