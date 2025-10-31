library(ggplot2)
library(dplyr)
library(sf)
library(smile)

bins_sturges <- function(x)
  diff(range(x))/nclass.Sturges(x)

proj_km <- gsub("\\+units=m", "\\+units=km",
                st_crs(3857)$proj4string)

## ibge_mg <-
##   readRDS("data/ibge/mg_ibge_shp.rds") |>
##   st_transform(proj_km)

ibge_bh <-
  readRDS("data/ibge/bh.rds") |>
  filter(nm_municipio == "BELO HORIZONTE")

## tse_mg <-
##   readRDS("data/votes/mg-voro.rds")

## muns <- unique(ibge_bh$cd_municipio) |>
##   substr(1, 6)

tse_bh <-
  readRDS("data/votes/bh-voro.rds")
## filter(cd_ibge == "310620")

sf_use_s2(FALSE)

tse_bh <-
  tse_bh |>
  st_transform(st_crs(ibge_bh)) |>
  filter(st_within(st_centroid(geometry),
                   nngeo::st_remove_holes(st_union(st_geometry(ibge_bh))),
                   sparse = FALSE)[, 1])

## tse_bh <- readRDS("data/votes/bh-voro.rds")

## total_voters_mg <-
##   sum(tse_mg$voto_nulo + tse_mg$voto_branco +
##       tse_mg$fernando_haddad +
##       tse_mg$jair_messias_bolsonaro)

## total_voters_bh <-
##   sum(tse_bh$voto_nulo + tse_bh$voto_branco +
##       tse_bh$fernando_haddad +
##       tse_bh$jair_messias_bolsonaro)

## total_voters_bh / total_voters_mg

## sum(ibge_bh$pop, na.rm = TRUE) /
##   sum(ibge_mg$pop, na.rm = TRUE)

## sprintf("%d (%s)", nrow(tse_bh),
##         scales::percent(nrow(tse_bh)/ nrow(tse_mg),
##                         accuracy = .01))

## sprintf("%d (%s)", nrow(ibge_bh),
##         scales::percent(nrow(ibge_bh)/ nrow(ibge_mg),
##                         accuracy = .01))

##--- Figure 1 (a) ----
fig_size <- 3.15
tse_bh |>
  mutate(geometry = st_centroid(geometry)) |>
  ggplot() +
  geom_sf(data = nngeo::st_remove_holes(st_union(st_geometry(ibge_bh))),
          fill = "gray30", color = 1) +
  ## geom_sf(aes(color = jair_messias_bolsonaro_pc),
  geom_sf(aes(color = voto_branco_pc + voto_nulo_pc),
          pch = 19,
          size = .15) +
  scale_color_viridis_c(option = "H",
                        guide = guide_colorbar(title = NULL,
                                               barwidth = unit(1.5 * 0.2, "cm"),
                                               barheight = unit(1.5 * 1.25, "cm")),
                        label = \(x) scales::percent(x, accuracy = 1)) +
  theme_void(base_size = .5 * 8) +
  theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      legend.position = c(.9, .325),
      legend.justification = c("right", "top"),
      legend.text = element_text(size = 1.5 * 4, hjust = 0),
      legend.box.just = "right",
      legend.ticks = element_blank()
  )

ggsave("img/votes_location_bh.png",
       width = fig_size * 2 / (1 + sqrt(5)),
       height = fig_size)
ggsave("img/votes_location_bh.pdf",
       width = fig_size * 2 / (1 + sqrt(5)),
       height = fig_size)

##--- Figure 1 (b) ----
ggplot(data = ibge_bh) +
  ## geom_sf(aes(color = jair_messias_bolsonaro_pc),
  geom_sf(aes(fill = prop_white), color = 1, lwd = .02) +
  scale_fill_viridis_c(option = "H", 
                       guide = guide_colorbar(title = NULL,
                                              barwidth = unit(1.5 * 0.2, "cm"),
                                              barheight = unit(1.5 * 1.25, "cm")),
                       label = \(x) scales::percent(x, accuracy = 1)) +
  geom_sf(data = nngeo::st_remove_holes(st_union(st_geometry(ibge_bh))),
          fill = "transparent", color = 1) +
  theme_void() +
  theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      legend.position = c(.9, .325),
      legend.justification = c("right", "top"),
      legend.box.just = "right",
      legend.ticks = element_blank(),
      legend.text = element_text(size = 1.5 * 4, hjust = 0)
  )

ggsave("img/white_census_bh.pdf",
       width = fig_size * 2 / (1 + sqrt(5)),
       height = fig_size)

ggsave("img/white_census_bh.png",
       width = fig_size * 2 / (1 + sqrt(5)),
       height = fig_size)

bh <- nngeo::st_remove_holes(st_union(st_geometry(tse_bh)))

## tse_bh <- filter(tse_bh,
##                  st_within(st_centroid(geometry), bh,
##                            sparse = FALSE))

plot_regions <-
  bind_rows(
      transmute(ibge_bh, base = "B[j]"),
      st_transform(transmute(tse_bh,  base = "V[i]"),
                   st_crs(ibge_bh))
  )

plot_regions <- mutate(plot_regions,
                       base = factor(base, levels = c("B[j]",
                                                      "V[i]")))

##--- Figure 2 (a) ----
ggplot(data = filter(plot_regions, base == "V[i]")) +
  geom_sf(data = bh, color = 1, lwd = .5,
          fill = "white") +
  geom_sf(fill = "gray70", color = 1, lwd = .1) +
  geom_sf(data = st_centroid(filter(plot_regions, base == "V[i]")),
          size = .5) +
  ## geom_sf(aes(color = jair_messias_bolsonaro_pc),
  ## facet_wrap( ~ base, labeller = label_parsed) +
  theme_void() +
  theme(
      axis.text = element_blank(),
      axis.ticks = element_blank()
  )

ggsave("img/regions_interest_bh_vor.png",
       type = "cairo")

##--- Figure 2 (b) ----
ggplot(data = filter(plot_regions, base == "B[j]")) +
  geom_sf(data = bh, color = 1, lwd = .5,
          fill = "white") +
  geom_sf(fill = "gray70", color = 1, lwd = .1) +
  ## geom_sf(aes(color = jair_messias_bolsonaro_pc),
  ## facet_wrap( ~ base, labeller = label_parsed) +
  theme_void() +
  theme(
      axis.text = element_blank(),
      axis.ticks = element_blank()
  )

ggsave("img/regions_interest_bh_ct.png",
       type = "cairo")

##--- Figure 3 ----

gg_circle <- function(r, xc, yc, color="black", fill=NA, ...) {
  x <- xc + r*cos(seq(0, pi, length.out=100))
  ymax <- yc + r*sin(seq(0, pi, length.out=100))
  ymin <- yc + r*sin(seq(0, -pi, length.out=100))
  annotate("ribbon", x = x, ymin = ymin,
           ymax = ymax,
           color = color,
           fill = fill, ...)
}

data(nl_ct)

## dt_all <- dt_all |>
##     group_by(cd_municipio) |>
##     summarise(nm_municipio = first(nm_municipio)) |>
##     ungroup()

nl_ct <-
  st_geometry(nl_ct) |>
  st_transform(proj_km)

mun_aux <- nl_ct |>
  st_union() |>
  nngeo::st_remove_holes()

my_centroid <-
  mun_aux |>
  st_centroid() |>
  st_coordinates()

ggplot(data = nl_ct) +
  geom_sf(color = 1, lwd = .25) +
  gg_circle(r = .75, xc = my_centroid[1, 1],
            yc = my_centroid[1, 2],
            fill = adjustcolor(col = 1,
                               alpha.f = .3),
            lty = 2,
            col = 1) +
  gg_circle(r = 2.5, xc = my_centroid[1, 1],
            yc = my_centroid[1, 2],
            fill = adjustcolor(col = 1,
                               alpha.f = .3),
            lty = 2,
            col = 1) +
  gg_circle(r = 5, xc = my_centroid[1, 1],
            yc = my_centroid[1, 2],
            fill = adjustcolor(col = 1,
                               alpha.f = .3),
            lty = 2,
            col = 1) +
  geom_point(aes(x = my_centroid[1, 1],
                 y = my_centroid[1, 2]),
             color = 2,
             pch = 19) +
  theme_void() +
  labs(x = NULL, y = NULL) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank())

ggsave("img/sim-radii.png")
ggsave("img/sim-radii.pdf")

##--- Figure 4 ----
## method of moments estimation
nn <- sum(ibge_bh$avg_income > 0)

xb <- mean(log(ibge_bh$avg_income[ibge_bh$avg_income > 0]),
           na.rm = TRUE)
s2 <- (1 - (1/nn)) *
  var(log(ibge_bh$avg_income[ibge_bh$avg_income > 0]),
      na.rm = TRUE)

mm_gamma <-
  c(xb * xb / s2, s2 / xb)

xxg <- seq(from = min(log(ibge_bh$avg_income[ibge_bh$avg_income > 0])),
           to = max(log(ibge_bh$avg_income[ibge_bh$avg_income > 0])),
           length.out = 200)

hist(log(ibge_bh$avg_income[ibge_bh$avg_income > 0]),
     probability = TRUE)
lines(xxg, dgamma(xxg,
                  shape = mm_gamma[1],
                  scale = mm_gamma[2]),
      lwd = 1.2, col = 2)

dt_aux <- data.frame(variable = "log_avg_income",
                     x        = xxg,
                     y        = dgamma(xxg,
                                       shape = mm_gamma[1],
                                       scale = mm_gamma[2]))

xb1 <- mean(ibge_bh$prop_white)
s22 <- (1 - (1/nn)) *
  var(ibge_bh$prop_white,
      na.rm = TRUE)

mm_beta1 <- (((xb1 / s22) * (1 - xb1)) - 1) *
  c(xb1, 1 - xb1)

xxb1 <- seq(from = min(ibge_bh$prop_white),
            to = max(ibge_bh$prop_white),
            length.out = 200)

hist(ibge_bh$prop_white, probability = TRUE)
lines(xxb1, dbeta(xxb1, mm_beta1[1], mm_beta1[2]),
      lwd = 1.2, col = 2)


dt_aux <- dt_aux |>
  bind_rows(data.frame(variable = "prop_white",
                       x        = xxb1,
                       y        = dbeta(xxb1, mm_beta1[1], mm_beta1[2])))

xb2 <- mean(ibge_bh$prop_elder)
s23 <- (1 - (1/nn)) *
  var(ibge_bh$prop_elder,
      na.rm = TRUE)

mm_beta2 <- (((xb2 / s23) * (1 - xb2)) - 1) *
  c(xb2, 1 - xb2)

xxb2 <- seq(from = min(ibge_bh$prop_elder),
            to = max(ibge_bh$prop_elder),
            length.out = 200)

hist(ibge_bh$prop_elder, probability = TRUE)
lines(xxb2, dbeta(xxb2, mm_beta2[1], mm_beta2[2]),
      lwd = 1.2, col = 2)

dt_aux <- dt_aux |>
  bind_rows(data.frame(variable = "prop_elder",
                       x        = xxb2,
                       y        = dbeta(xxb2, mm_beta2[1], mm_beta2[2])))

dt_aux <- dt_aux |>
  mutate(variable = case_when(
             variable == "prop_elder" ~ "Proportion of elder people",
             variable == "prop_white" ~ "Proportion of white people",
             TRUE                     ~ "Log-transformed avg. income",
             ))

ibge_aux <- ibge_bh |>
  st_drop_geometry() |>
  mutate(log_avg_income = log(avg_income)) |>
  select(log_avg_income, prop_elder,
         prop_white) |>
  tidyr::pivot_longer(cols = 1:3, names_to = "variable",
                      values_to = "observed") |>
  mutate(variable = case_when(
             variable == "prop_elder" ~ "Proportion of elder people",
             variable == "prop_white" ~ "Proportion of white people",
             TRUE                     ~ "Log-transformed avg. income",
             ))

ggplot(data = ibge_aux) +
  geom_histogram(aes(x = observed, y = ..density..),
                 color = 1,
                 binwidth = bins_sturges,
                 fill = "gray70") +
  geom_line(data = dt_aux,
            aes(x = x, y = y),
            color = 2, lwd = 1) +
  facet_wrap(~ variable, scales = "free") +
  theme_bw() +
  theme(strip.background = element_rect(fill = "white"))
ggsave("img/method-of-moments-estimates.pdf",
       width = 7,
       height = 3)
ggsave("img/method-of-moments-estimates.png",
       width = 7,
       height = 3)

##--- Figure 5 ----

d05 <- 1

eval_dists <- seq(from = 0, to = 2, length.out = 400L)
  
corr_dt <- data.frame(r = eval_dists) |>
  mutate(wendland = smile:::gw_cov(matrix(r),
                                   1,
                                   phi = smile::find_phi(d = d05, kappa = 0,
                                                         mu2 = 2.5,
                                                         family = "gw"),
                                   mu = 2.5, kappa = 0) |> as.numeric(),
         matern_05 =
           smile:::mat_cov(matrix(r), 1,
                           phi = smile::find_phi(d = d05, nu = .5,
                                                 family = "matern"),
                           nu = .5) |> as.numeric(),
         matern_15 =
           smile:::mat_cov(matrix(r), 1,
                           phi = smile::find_phi(d = d05, nu = 1.5,
                                                 family = "matern"),
                           nu = 1.5) |> as.numeric(),
         matern_25 =
           smile:::mat_cov(matrix(r), 1,
                           phi = smile::find_phi(d = d05, nu = 2.5,
                                                 family = "matern"),
                           nu = 2.5) |> as.numeric(),
         gauss =
           smile:::gauss_cov(matrix(r), 1,
                             phi = sqrt( - .5 * d05 * d05 / log(.05))) |>
           as.numeric())

corr_dt <- corr_dt |>
  tidyr::pivot_longer(cols = 2:6, names_to = "func", values_to = "corr") |>
  mutate(func = ifelse(func == "wendland", "Wendland",
                ifelse(func == "gauss", "Gaussian",
                       stringr::str_to_sentence(gsub("_", " ", func))))) |>
  mutate(func = ifelse(func == "Matern 05", "Matern (nu == 1/2)",
                ifelse(func == "Matern 15", "Matern (nu == 3/2)",
                ifelse(func == "Matern 25", "Matern (nu == 5/2)",
                       func))))

ggplot(data = corr_dt) +
  geom_line(aes(x = r, y = corr,
                ## lty = func,
                color = func)) +
  scale_color_discrete(labels = function(x) parse(text = x),
                       guide = guide_legend(title.theme = element_blank(),
                                            label.position = "left")) +
  geom_vline(xintercept = d05, lty = 2) +
  ## facet_wrap(~ kappa, labeller = label_parsed) +
  theme_classic() +
  theme(legend.position = c(.85, .8)) +
  ylab(expression(rho(r, theta)))

ggsave(filename = "img/correlations.pdf",
       width = 5, height = 5 * 2 / (1 + sqrt(5))) ## golden ratio

ggsave(filename = "img/correlations.png",
       width = 5, height = 5 * 2 / (1 + sqrt(5)))

