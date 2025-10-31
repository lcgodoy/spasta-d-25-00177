library(ggplot2)
library(smile)
library(data.table)
library(dplyr)
library(spdep)
library(sf)

set.seed(130)

## first input selects the covariance model, while the second the variable.
sinput <- ifelse(rep(interactive(), 2),
                 c("1", "2"),
                 commandArgs(trailingOnly = TRUE))

sinput <- as.integer(sinput)
vrbl <- sinput[1]
cmodel <- sinput[2]

variables <- c("pc1",
               "prop_elder", "prop_white",
               "log_income", "hh_density")

##--- load data ----

proj_km <- gsub("\\+units=m", "\\+units=km",
                st_crs(3857)$proj4string)

my_dt <- readRDS("data/ibge/bh.rds") |>
    st_transform(proj_km)

my_dt <- my_dt |>
    mutate(log_income = log1p(avg_income))

if (vrbl == 1) {
  pc2 <- princomp(x = st_drop_geometry(select(my_dt,
                                              log_income,
                                              hh_density,
                                              prop_elder,
                                              prop_white)),
                  cor = TRUE)
  my_dt <- my_dt |>
    transform(pc1 = pc2$scores[, 1],
              pc2 = pc2$scores[, 2])
}

dt_vor <- readRDS("data/votes/bh-voro.rds") |>
  st_transform(proj_km)

spm_ibge <-
    sf_to_spm(sf_obj = my_dt,
              n_pts  = 4 * NROW(my_dt),
              type   = "regular",
              by_polygon = FALSE,
              poly_ids = "cd_setor",
              var_ids  = variables[vrbl])

##--- fitting model ----

bb <- st_bbox(my_dt)
kp  <- 0
mu2 <- 1.5
nu  <- ifelse(cmodel %in% c(1, 2), .5, 1.5)
mod_str <- ifelse(cmodel == 1, "gw", "matern")

nphi <- 20
max_dist <- unname(sqrt((bb[1] - bb[3])^2 + (bb[2] - bb[4])^2))
min_dist <- .005 * max_dist

fit_par <-
    fit_spm2(x = spm_ibge,
             model = mod_str,
             nu = nu,
             kappa = kp,
             mu2 = mu2,
             comp_hess = FALSE,
             phi_min = find_phi(min_dist,
                                family = mod_str,
                                nu = nu,
                                kappa  = kp,
                                mu2    = mu2),
             phi_max = find_phi(.5 * max_dist,
                                family = mod_str,
                                nu = nu,
                                kappa  = kp,
                                mu2    = mu2),
             cores = 1,
             nphi  = nphi)

##--- predictions ----

preds <- predict_spm(x = dt_vor,
                     spm_obj = fit_par,
                     id_var = "zon_sec_char")

fit_par$call_data <- NULL

fit_file <-
  file.path("data/results",
            sprintf("fit_%s_%s.rds",
                    variables[vrbl],
                    cmodel))

pred_file <-
  file.path("data/results",
            sprintf("pred_%s_%s.rds",
                    variables[vrbl],
                    cmodel))

saveRDS(fit_par, file = fit_file)
saveRDS(preds, file = pred_file)
