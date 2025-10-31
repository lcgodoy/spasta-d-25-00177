library(smile)
library(sf)
library(ggplot2)
library(dplyr)

aic_info <- function(fl_path) {
  variable <-
    ifelse(grepl("hh_density", fl_path), "household density",
    ifelse(grepl("log_income", fl_path), "log-trans. avg. income",
    ifelse(grepl("prop_elder", fl_path), "elder people %",
    ifelse(grepl("prop_white", fl_path), "white people %",
    ifelse(grepl("spc1", fl_path), "SPCA", "PCA")))))
  cor_model <-
    ifelse(grepl("_1", fl_path), "W",
    ifelse(grepl("_2", fl_path), "M(1/2)", "M(3/2)"))
  aic <- AIC(readRDS(fl_path))
  data.frame(variable = variable,
             cor = cor_model,
             aic = aic)
}

all_fits <-
  list.files("data/results",
             pattern = "^fit_",
             full.names = TRUE) |>
  lapply(aic_info)

all_fits <- bind_rows(all_fits)
rownames(all_fits) <- NULL

all_fits |>
  group_by(variable) |>
  mutate(aic = aic - min(aic)) |>
  ungroup() |>
  tidyr::pivot_wider(id_cols = variable,
                     names_from = cor,
                     values_from = aic) |>
  print() |>
  xtable::xtable(digits = 3, caption = "overall") |>
  print(include.rownames = FALSE)

##--- est info ----

est_info <- function(fl_path) {
  summary_spm_fit(readRDS(fl_path))
}

pc1_ests <-
  list.files("data/results",
             pattern = "^fit_pc1",
             full.names = TRUE) |>
  lapply(est_info)

## practical range Wendland

target_corr <- .05
phi <- pc1_ests[[1]][3, 2]
var_phi <- phi * (1 - target_corr^(1/3)) 

stats::uniroot(f = function(x) {
  z <- x / pc1_ests[[3]][3, 2]
  (1 + z) * exp(- z) - .05
}, interval = c(0, 100))

eval_dists <- seq(from = 0, to = 4, length.out = 400L)

corr_dt <- data.frame(r = eval_dists) |>
  mutate(wendland = smile:::gw_cov(matrix(r),
                                   1,
                                   phi = pc1_ests[[1]][3, 2],
                                   mu = 2.5,
                                   kappa = 0) |>
           as.numeric(),
         matern_05 =
           smile:::mat_cov(matrix(r), 1,
                           phi = pc1_ests[[2]][3, 2],
                           nu = .5) |>
           as.numeric(),
         matern_15 =
           smile:::mat_cov(matrix(r), 1,
                           phi = pc1_ests[[3]][3, 2],
                           nu = 1.5) |>
           as.numeric())

corr_dt <- corr_dt |>
  tidyr::pivot_longer(cols = 2:4, names_to = "func",
                      values_to = "corr") |>
  mutate(func = ifelse(func == "wendland", "Wendland",
                       stringr::str_to_sentence(gsub("_", " ", func)))) |>
  mutate(func = ifelse(func == "Matern 05", "Matern (nu == 1/2)",
                ifelse(func == "Matern 15", "Matern (nu == 3/2)",
                       func)))

ggplot(data = corr_dt) +
  geom_line(aes(x = r, y = corr,
                ## lty = func,
                color = func)) +
  scale_color_discrete(labels = function(x) parse(text = x),
                       guide = guide_legend(title.theme = element_blank(),
                                            label.position = "left")) +
  theme_classic() +
  theme(legend.position = c(.85, .8)) +
  ylab(expression(rho(r, theta)))

ggsave(filename = "manuscript/img/corr-fun-obs.pdf",
       width = 5, height = 5 * 2 / (1 + sqrt(5))) ## golden ratio
