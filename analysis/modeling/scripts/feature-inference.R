library(tidyverse)
library(cmdstanr)
library(rutils)
library(ggrepel)
library(grid)
library(gridExtra)
library(furrr)
library(loo)

# Root path
path_root = dirname(dirname(rstudioapi::getSourceEditorContext()$path))

utils_loc <- c(paste0(path_root,"/utils/plotting-utils.R"), 
               paste0(path_root,"/utils/utils.R"))
walk(utils_loc, source)


# Load Data and Preprocess Them -------------------------------------------

setwd(path_root)
tbl_both <- readRDS(file = "data/infpro_task-cat_beh/tbl_both.RDS")
tbl_train <- readRDS(file = "data/infpro_task-cat_beh/tbl_train.RDS")
tbl_transfer <- readRDS(file = "data/infpro_task-cat_beh/tbl_transfer.RDS")

# params to revert back to untransformed space
mean_d1i <- mean(tbl_both$d1i)
sd_d1i <- sd(tbl_both$d1i)
mean_d2i <- mean(tbl_both$d2i)
sd_d2i <- sd(tbl_both$d2i)
l_pars_tf <- list(
  mean_d1i = mean_d1i, sd_d1i = sd_d1i, mean_d2i = mean_d2i, sd_d2i = sd_d2i
)


model_ids <- unique(tbl_train$participant)
model_ids <- setNames(model_ids, sub("^sub_", "", model_ids))

tbl_completion_prep <- read_csv("data/infpro_task-cat_beh/behavior-inference_data.csv") %>%
  filter(representation == "prototype") %>%
  rename(cuedim = cue_dim, respdim = resp_dim, resp_i = resp_val) %>%
  mutate(participant = unname(model_ids[as.character(participant)])) %>%
  arrange(run, block) %>%
  group_by(participant, category, cuedim, cue_val, respdim) %>%
  mutate(rep = row_number()) %>%
  ungroup()

tbl_completion <- tbl_completion_prep %>%
  select(participant, category, rep, cuedim, cue_val, respdim, resp_i, distance)

n_workers_available <- parallel::detectCores()
plan(multisession, workers = n_workers_available - 2)
safe_distances <- safely(distance_from_model_based_inference)

p_ids <- sort(unique(tbl_completion_prep$participant))


# GCM ---------------------------------------------------------------------


l_results_gcm <- future_map(
  p_ids, 
  safe_distances, 
  tbl_completion = tbl_completion, 
  tbl_train = tbl_train, 
  l_pars_tf = l_pars_tf,
  modeltype = "gcm",
  .progress = TRUE
)


l_gcm_results <- map(l_results_gcm, "result")
map(l_results_gcm, "error") %>% reduce(c)
saveRDS(l_gcm_results, file = "data/infpro_task-cat_beh/inference-gcm-based.RDS")

tbl_gcm_results <- map(l_gcm_results, "tbl_empirical") %>% reduce(rbind)
tbl_gcm_results <- tbl_gcm_results %>%
  arrange(rep, participant, cue_val, cuedim)
tbl_completion <- tbl_completion %>%
  arrange(rep, participant, cue_val, cuedim)

tbl_gcm_results <- tbl_gcm_results %>% 
  left_join(
    tbl_completion %>% rename(distance_pt_phys = distance) %>% select(-resp_i),
    by = c("participant", "category", "rep", "cuedim", "cue_val", "respdim")
    )

tbl_gcm_results %>% 
  mutate(distance = abs(distance)) %>%
  rename(GCM = distance, `Physical PT` = distance_pt_phys) %>%
  pivot_longer(c(GCM, `Physical PT`)) %>% 
  ggplot(aes(value, group = name)) +
  geom_density(aes(color = name)) +
  theme_bw() +
  scale_color_brewer(palette = "Set1", name = "Model") +
  labs(x = "Distance", y = "Density")

tbl_gcm_results %>% 
  rename(GCM = distance) %>%
  ggplot(aes(GCM)) +
  geom_density() +
  theme_bw() +
  scale_color_brewer(palette = "Set1", name = "Model") +
  labs(x = "Distance", y = "Density")

ggplot(tbl_gcm_results %>% filter(category == "A"), aes(resp_i, group = cuedim)) +
  geom_density() +
  facet_grid(cuedim ~ cue_val)


tbl_lookup <- map(l_gcm_results, "tbl_lookup") %>%
  reduce(rbind) %>%
  mutate(participant = as.integer(sub("^sub_", "", participant)))

write.csv(tbl_lookup, "data/infpro_task-cat_beh/gcm-inference-distances.csv")

# plot heat maps for some exemplary participants
# cue x1
ggplot(
  tbl_lookup %>% 
    filter(participant > 140 & participant %% 2 == 0) %>%
    mutate(category = str_c("Category = ", category))
  , aes(d1i, resp_i)
) + geom_tile(aes(fill = distance)) +
  facet_grid(participant ~ category) +
  scale_fill_gradient2(name = "Distance", low = "#FF6666", high = "#339966") +
  scale_x_continuous(breaks = seq(0, 10, by = 2)) +
  scale_y_continuous(breaks = seq(0, 10, by = 2)) +
  theme_bw() +
  labs(x = "Cue", y = "Response")


# cue x2
ggplot(
  tbl_lookup %>% 
    filter(participant > 140 & participant %% 2 == 1) %>%
    mutate(category = str_c("Category = ", category))
  , aes(resp_i, d2i)
  ) + geom_tile(aes(fill = distance)) +
  facet_grid(participant ~ category) +
  scale_fill_gradient2(name = "Distance", low = "#FF6666", high = "#339966") +
  scale_x_continuous(breaks = seq(0, 10, by = 2)) +
  scale_y_continuous(breaks = seq(0, 10, by = 2)) +
  theme_bw() +
  labs(x = "Response", y = "Cue")





l_posteriors <- map(p_ids, load_parameter_posteriors)
l_c <- map(l_posteriors, ~ .x$gcm$c)
tbl_c <- reduce(l_c, cbind) %>% as.data.frame()
colnames(tbl_c) <- p_ids
tbl_c$trial_id <- 1:nrow(tbl_c)
tbl_c %>% pivot_longer(-trial_id) %>%
  ggplot(aes(value)) +
  geom_histogram(color = "white", fill = "dodgerblue") +
  facet_wrap(~ name)





# Gaussian Prototype ------------------------------------------------------

l_results_gaussian <- future_map(
  p_ids, 
  safe_distances, 
  tbl_completion = tbl_completion, 
  tbl_train = tbl_train, 
  l_pars_tf = l_pars_tf,
  modeltype = "gaussian",
  .progress = TRUE
)

l_gaussian_results <- map(l_results_gaussian, "result")
map(l_results_gaussian, "error") %>% reduce(c)
saveRDS(l_gaussian_results, file = "data/infpro_task-cat_beh/inference-gaussian-based.RDS")


tbl_gaussian_results <- map(l_gaussian_results, "tbl_empirical") %>% reduce(rbind)
tbl_gaussian_results <- tbl_gaussian_results %>%
  arrange(rep, participant, cue_val, cuedim)
tbl_completion <- tbl_completion %>%
  arrange(rep, participant, cue_val, cuedim)

tbl_gaussian_results <- tbl_gaussian_results %>% 
  left_join(
    tbl_completion %>% rename(distance_pt_phys = distance) %>% select(-resp_i),
    by = c("participant", "category", "rep", "cuedim", "cue_val", "respdim")
  )



tbl_gaussian_results %>% 
  mutate(distance = abs(distance)) %>%
  rename(Gaussian = distance, `Physical PT` = distance_pt_phys) %>%
  pivot_longer(c(Gaussian, `Physical PT`)) %>% 
  ggplot(aes(value, group = name)) +
  geom_density(aes(color = name)) +
  theme_bw() +
  scale_color_brewer(palette = "Set1", name = "Model") +
  labs(x = "Distance", y = "Density")

tbl_gaussian_results %>% 
  rename(Gaussian = distance) %>%
  ggplot(aes(Gaussian)) +
  geom_density() +
  theme_bw() +
  scale_color_brewer(palette = "Set1", name = "Model") +
  labs(x = "Distance", y = "Density")

ggplot(tbl_gaussian_results %>% filter(category == "A"), aes(resp_i, group = cuedim)) +
  geom_density() +
  facet_grid(cuedim ~ cue_val)


tbl_lookup <- map(l_gaussian_results, "tbl_lookup") %>%
  reduce(rbind) %>%
  mutate(participant = as.integer(sub("^sub_", "", participant)))

write.csv(tbl_lookup, "data/infpro_task-cat_beh/gaussian-inference-distances.csv")
