library(ggplot2)
library(smile)
library(data.table)
library(dplyr)
library(spdep)
library(sf)

set.seed(130)

##--- load data ----

proj_km <- gsub("\\+units=m", "\\+units=km",
                st_crs(3857)$proj4string)

my_dt <- readRDS("data/ibge/bh.rds") |>
    st_transform(proj_km)

my_dt <- my_dt |>
    mutate(log_income = log1p(avg_income))

##--- visualizing data ----

plot(my_dt[c("prop_elder", "avg_age", "prop_white", "log_income")],
     border = "transparent")

##--- analyzing correlations ----

st_drop_geometry(select(my_dt, log_income,
                        hh_density, prop_elder,
                        prop_white)) |>
    cor()

pc2 <- princomp(x = st_drop_geometry(select(my_dt,
                                            log_income,
                                            hh_density,
                                            prop_elder,
                                            prop_white)),
                cor = TRUE)

summary(pc2)
loadings(pc2)

my_dt <- my_dt |>
    transform(pc1 = pc2$scores[, 1],
              pc2 = pc2$scores[, 2])

par(mfrow = c(2, 3))
for (var in
     c("prop_elder", "prop_white",
       "log_income", "hh_density",
       "pc1", "pc2")) {
    hist(my_dt[[var]], main = var)
}

neigh <- poly2nb(pl = my_dt[-3197,])

mi_test_1 <- moran.mc(my_dt$log_income[-3197],
                      nb2listw(neigh, style = "W",
                               zero.policy = TRUE),
                      nsim = 500)

mi_test_2 <- moran.mc(my_dt$hh_density[-3197],
                      nb2listw(neigh, style = "W",
                               zero.policy = TRUE),
                      nsim = 500)

mi_test_3 <- moran.mc(my_dt$prop_elder[-3197],
                      nb2listw(neigh, style = "W",
                               zero.policy = TRUE),
                      nsim = 500)

mi_test_4 <- moran.mc(my_dt$prop_white[-3197],
                      nb2listw(neigh, style = "W",
                               zero.policy = TRUE),
                      nsim = 500)

mi_test_1
mi_test_2
mi_test_3
mi_test_4
## rejects the null of randomly dispersed data

##--- fitting model and calc predictions ----

dt_vor <- readRDS("data/votes/bh-voro.rds")

spm_ibge <-
    sf_to_spm(sf_obj = my_dt,
              n_pts  = 5 * NROW(my_dt),
              type   = "regular",
              by_polygon = FALSE,
              poly_ids = "cd_setor",
              var_ids  = "pc1")

ggplot(data = spm_ibge$grid,
         aes(color = cd_setor)) +
  guides(color = "none") +
  geom_sf() +
  scale_color_viridis_d(option = "H") +
  theme_bw() +
  theme(axis.text = element_blank())

##--- fitting models ----

bb <- st_bbox(my_dt)
kp  <- 0
mu2 <- 1.5
nu  <- .5

nphi <- 20
min_dist <- sapply(spm_ibge$dists, \(x) min(x[x > 0])) |>
  min()
max_dist <- unname(sqrt((bb[1] - bb[3])^2 + (bb[2] - bb[4])^2))

fit_par <-
    fit_spm2(x = spm_ibge,
             model = "gw",
             nu = nu,
             kappa = kp,
             mu2 = mu2,
             comp_hess = FALSE,
             phi_min = find_phi(min_dist,
                                family = "gw",
                                kappa  = kp,
                                mu2    = mu2),
             phi_max = find_phi(.5 * max_dist,
                                family = "gw",
                                kappa  = kp,
                                mu2    = mu2),
             cores = 4,
             nphi    = nphi)


theta_st_1 <- c("phi" = 1)

fit_pc1 <-
    fit_spm(x = spm_ibge2,
            theta_st = theta_st_1,
            model = "gw",
            nu = nu,
            kappa = kp,
            mu2 = mu2,
            ## nu = .5,
            apply_exp = TRUE,
            control   = list(maxit = 500))

summary_spm_fit(fit_pc1)

##--- predictions ----

preds <- predict_spm(x = dt_vor,
                     spm_obj = fit_pc2,
                     id_var = "zon_sec_char")

##--- output ----

head(preds)

plot(preds$pred_agg[c("jair_messias_bolsonaro_pc", "mu_pred", "se_pred")])

obs_pred <- transmute(my_dt, variable = pc1, class = "Observed") |>
  rbind(transmute(preds$pred_agg,
                  variable = mu_pred, class = "Predicted"))

ggplot(data = obs_pred,
       aes(fill = variable)) +
    geom_sf(col = "white", lwd = .05) +
    scale_fill_viridis_c(option = "H") +
    facet_wrap(~ class) +
    theme_minimal()

ggplot(data = obs_pred,
       aes(x = variable)) +
    geom_density() +
    facet_wrap(~ class) +
    theme_minimal()

##--- paper figs ----

preds <- preds$pred_agg |>
    mutate(null_blank = voto_branco_pc + voto_nulo_pc) |>
    rename("haddad" = "fernando_haddad_pc",
           "bolsonaro" = "jair_messias_bolsonaro_pc") |>
    select(- voto_branco_pc, - voto_nulo_pc)
    
preds <- preds |>
    mutate(mu_lower = mu_pred - qnorm(.975) * se_pred,
           mu_upper = mu_pred + qnorm(.975) * se_pred)

preds2 <- as.data.table(preds)

preds2 <- melt(preds2, id.vars = c("zon_sec_char", "mu_pred",
                                   "mu_lower", "mu_upper"),
               measure.vars = c("haddad", "bolsonaro", "null_blank"),
               variable.name = "vote")

preds2[, vote := stringr::str_to_title(gsub("_", "/", vote))]

ggplot(data = preds2,
       aes(x = mu_pred,
           y = value,
           color = vote)) +
    geom_point(alpha = .9) +
    geom_smooth(method = "lm",
                se     = FALSE) +
    geom_hline(yintercept = .5, lty = 2,
               lwd = 1.2) +
    scale_color_manual(values = c("darkgreen", "red",
                                  "darkblue")) +
    scale_y_continuous(label = scales::percent) +
    theme_bw()

preds2 <- mutate(preds2,
                 vote = factor(vote,
                               levels = c("Haddad",
                                          "Null/Blank",
                                          "Bolsonaro")))

ggplot(data = preds2,
       aes(x = mu_pred,
           y = value)) +
    geom_point(alpha = .6) +
    ## geom_linerange(aes(xmin = mu_lower,
    ##                    xmax = mu_upper)) +
    geom_smooth(method = "loess",
                se     = TRUE,
                color  = 2) +
    geom_hline(yintercept = .5, lty = 2,
               lwd = 1.2) +
    scale_y_continuous(label = scales::percent) +
    facet_wrap(~ vote) +
    labs(x = "PC1",
         y = "% of votes") +
    theme_bw()

ggsave("manuscript/img/pc1_vs_votes.png", type = "cairo",
       width = 12, height = 5.6)

ggsave("manuscript/img/pc1_vs_votes.pdf",
       width = 12, height = 5.6)

preds |>
    st_drop_geometry() |>
    select(mu_pred, haddad, null_blank, bolsonaro) |>
    cor(method = "pearson")

with(preds, cor.test(mu_pred, haddad, method = "pearson")$conf.int)
with(preds, cor.test(mu_pred, null_blank, method = "pearson")$conf.int)
with(preds, cor.test(mu_pred, bolsonaro, method = "pearson")$conf.int)
