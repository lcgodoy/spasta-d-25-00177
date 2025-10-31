library(ggplot2)
library(smile)
library(data.table)
library(dplyr)
library(spdep)
library(sf)

set.seed(130)

## first input selects the covariance model, while the second the variable.
sinput <- ifelse(interactive(),
                 "1",
                 commandArgs(trailingOnly = TRUE))

sinput <- as.integer(sinput)
cmodel <- sinput[1]

##--- load data ----

proj_km <- gsub("\\+units=m", "\\+units=km",
                st_crs(3857)$proj4string)

my_dt <- readRDS("data/ibge/bh.rds") |>
    st_transform(proj_km)

my_dt <- my_dt |>
    mutate(log_income = log1p(avg_income))

neigh <- poly2nb(pl = my_dt)

plot(neigh, st_geometry(my_dt))

W <- nb2mat(neigh,
            style = "W",
            zero.policy = TRUE)

X <-
  st_drop_geometry(select(my_dt,
                          log_income,
                          hh_density,
                          prop_elder,
                          prop_white)) |>
  mutate(across(where(is.numeric), \(x) as.numeric(scale(x))))

aux_mat <- crossprod(as.matrix(X), W + t(W)) %*%
  as.matrix(X)

aux_mat <- aux_mat / (2 * NROW(X))

eig_dec <- eigen(aux_mat)

eig_dec$values / sum(eig_dec$values)

eig_dec$vectors

sp_pc <- as.matrix(X) %*% eig_dec$vectors

my_dt <- my_dt |>
  transform(spc1 = sp_pc[, 1],
            spc2 = sp_pc[, 2])

dt_vor <- readRDS("data/votes/bh-voro.rds") |>
  st_transform(proj_km)

spm_ibge <-
    sf_to_spm(sf_obj = my_dt,
              n_pts  = 4 * NROW(my_dt),
              type   = "regular",
              by_polygon = FALSE,
              poly_ids = "cd_setor",
              var_ids  = "spc1")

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
                    "spc1",
                    cmodel))

pred_file <-
  file.path("data/results",
            sprintf("pred_%s_%s.rds",
                    "spc1",
                    cmodel))

saveRDS(fit_par, file = fit_file)
saveRDS(preds, file = pred_file)
