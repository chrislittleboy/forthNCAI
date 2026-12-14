## Starting with .csv of clean data (from clean_survey_data.R), generate 
## data frames of weight survey responses for computation. 

# SETUP 
library(tidyverse)
library(openNCAI)

# LOAD DATA
clean_svy_dat <- file.path("imp_wts_survey", 
                                 "imp_wts_svy_clean_2026-11-18_15:28:28")
clean <- read_csv(clean_svy_dat)
# View(clean)

# GET WEIGHT VECTORS 
# First get subsets containing only the weights in each set:

# Between-group weights
svy_between_weights <- clean |> 
  select(matches("^g\\d_"))
names(svy_between_weights)

# Provisioning service weights
svy_within_prov_weights <- clean |> 
  select(matches("^p\\d_"))
names(svy_within_prov_weights)

# Regulating and maintenance service weights
svy_within_regu_weights <- clean |> 
  select(matches("^r\\d_"))
names(svy_within_regu_weights)

# Provisioning service weights
svy_within_cult_weights <- clean |> 
  select(matches("^c\\d_"))
names(svy_within_cult_weights)

# Just for now, to try out, we could see how Scotland's NCAI changes if we 
# used the mean of the F2O sweights.

# Get mean of between weights
f2o_mean_between <- setNames(
  lapply(svy_between_weights, mean),
  names(ns_es_label_tree)
)

# Join the three within weight vectors in a list
within_weights_list <- list(
  svy_within_prov_weights,
  svy_within_regu_weights,
  svy_within_cult_weights
) |> setNames(names(ns_es_label_tree))

# Get the mean of each vector, and apply the labels
f2o_mean_within <- Map(
  \(df, labels) setNames(lapply(df, mean), labels),
    # New to me, but I've just learned that \(thing) is new shorthand for 
    # function(thing)
  within_weights_list,
  ns_es_label_tree
)

# Calculate original Scotland's NCAI (use openNCAI package data):
scotncaiorig <- get_ncai(habitat_extent = ns_habitat_extent,
                         ci_scores = ns_ci_scores,
                         habitats_label_tree = ns_habitats_label_tree, 
                         es_label_tree = ns_es_label_tree,
                         year_list = ns_year_list,
                         provision_per_unit_scores = ns_provision_per_unit_scores,
                         between_importance_scores = ns_between_importance_scores,
                         within_importance_scores = ns_within_importance_scores,
                         ci_relevance_matrices = ns_ci_relevance_matrices,
                         indicator_directory = ns_indicator_directory) |> 
  tibble::rownames_to_column("year") |>
  mutate(year = as.integer(year))
  # Rownames to column for graphing with ggplot

# Calculate it with same data but using mean of the weights from the survey:
scotncaif2o <- get_ncai(habitat_extent = ns_habitat_extent,
                         ci_scores = ns_ci_scores,
                         habitats_label_tree = ns_habitats_label_tree, 
                         es_label_tree = ns_es_label_tree,
                         year_list = ns_year_list,
                         provision_per_unit_scores = ns_provision_per_unit_scores,
                         between_importance_scores = f2o_mean_between,
                         within_importance_scores = f2o_mean_within,
                         ci_relevance_matrices = ns_ci_relevance_matrices,
                         indicator_directory = ns_indicator_directory) |> 
  tibble::rownames_to_column("year") |>
  mutate(year = as.integer(year))

# Append the two sets:
both <- bind_rows(orig = scotncaiorig, f2o = scotncaif2o, .id = "series")

# And graph them:
ggplot(both, aes(x = year, y = smoothed_index, colour = series)) +
  geom_line()
# The two versions are quite close. 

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
# at least some people are cautious about downweighting any items, and 
# instead tend towards leaving them at 20. 
