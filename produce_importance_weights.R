## Starting with .csv of clean data (from clean_survey_data.R), generate 
## data frames of weight survey responses for computation. 

# SETUP 
library(tidyverse)
library(openNCAI)

# REMEMBER data should be in OneDrive for now.
# raw_data_location <- "WHERE"

# LOAD DATA
clean_svy_dat <- file.path(raw_data_location, 
                           "imp_wts_svy_clean_2026-12-14_141405") # CHECK YOURS
clean <- read_csv(clean_svy_dat)
# View(clean)

# GET WEIGHT VECTORS 

# First get subsets containing only the weights in each set:

# A list of other variables to keep:
keeplist <- c("id", 
              "sample_group", 
              "expertise", 
              "confid_ownopin", 
              "confid_manyopin")

# Between-group weights
full_between_weights <- clean |> 
  select(matches("^g\\d_") | any_of(keeplist))

svy_between_weights <- full_between_weights |> 
  select(-any_of(keeplist))

# Provisioning service weights
full_within_prov_weights <- clean |> 
  select(matches("^p\\d_") | any_of(keeplist))
svy_within_prov_weights <- full_within_prov_weights |> 
  select(-any_of(keeplist))

# Regulating and maintenance service weights
full_within_regu_weights <- clean |> 
  select(matches("^r\\d_") | any_of(keeplist))
svy_within_regu_weights <- full_within_regu_weights |> 
  select(-any_of(keeplist))

# Provisioning service weights
full_within_cult_weights <- clean |> 
  select(matches("^c\\d_") | any_of(keeplist))
svy_within_cult_weights <- full_within_cult_weights |> 
  select(-any_of(keeplist))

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
# More stretch in our version - respondents tended to use bigger weights?
# Reminder we should revisit the size of the constant. 

