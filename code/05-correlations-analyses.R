library(smile)
library(sf)
library(ggplot2)
library(dplyr)

pred_info <- function(fl_path) {
  variable <-
    ifelse(grepl("hh_density", fl_path), "household density",
    ifelse(grepl("log_income", fl_path), "log-trans. avg. income",
    ifelse(grepl("prop_elder", fl_path), "elder people %",
    ifelse(grepl("prop_white", fl_path), "white people %",
    ifelse(grepl("spc1", fl_path), "SPCA", "PCA")))))
  cor_model <-
    ifelse(grepl("_1", fl_path), "W",
    ifelse(grepl("_2", fl_path), "M(1/2)", "M(3/2)"))
  preds <- readRDS(fl_path)$pred_agg
  dplyr::mutate(preds,
                variable = variable,
                cor = cor_model,
                .before = 2) |>
    dplyr::mutate(null_blank = voto_branco_pc + voto_nulo_pc) |>
    dplyr::rename("haddad" = "fernando_haddad_pc",
                  "bolsonaro" = "jair_messias_bolsonaro_pc") |>
    dplyr::select(- voto_branco_pc, - voto_nulo_pc)
}

all_preds <-
  list.files("data/results",
             pattern = "^pred_",
             full.names = TRUE) |>
  lapply(pred_info)

lapply(all_preds, \(preds) {
  preds |>
    st_drop_geometry() |>
    select(mu_pred, haddad, null_blank, bolsonaro) |>
    cor(method = "pearson")
})

all_preds <- bind_rows(all_preds)
rownames(all_preds) <- NULL

##--- Figure S.1 ----

all_preds |>
  filter(cor == "M(1/2)") |>
  group_by(variable) |>
  mutate(mu_pred = as.numeric(scale(mu_pred))) |>
  ungroup() |>
  tidyr::pivot_longer(cols = c("haddad", "bolsonaro", "null_blank"),
                      names_to = "candidate",
                      values_to = "votes_pct") |>
  mutate(candidate = factor(candidate,
                            levels = c("haddad", "null_blank",
                                       "bolsonaro"),
                            labels = c("Haddad",
                                       "Null/Blank",
                                       "Bolsonaro"))) |>
  mutate(variable = factor(variable,
                           levels = c("log-trans. avg. income",
                                      "household density",
                                      "elder people %",
                                      "white people %",
                                      "PCA",
                                      "SPCA"),
                           labels = c("log(avg. income)",
                                      "Household density",
                                      "% of elder people",
                                      "% white people",
                                      "PCA",
                                      "SPCA"))) |>
  ggplot(data = _,
         aes(x = mu_pred,
             y = votes_pct)) +
  geom_point(alpha = .6) +
  geom_smooth(method = "loess",
              se     = TRUE,
              color  = 2) +
  geom_hline(yintercept = .5,
             lty = 2,
             lwd = .8) +
  scale_y_continuous(label = scales::percent,
                     limits = c(0, 1)) +
  facet_grid(variable ~ candidate) +
  ggpubr::stat_cor(aes(label = after_stat(sprintf("%.2f", r))),
                   geom = "label") +
  labs(x = NULL,
       y = "% of votes") +
  theme_bw() +
  theme(strip.background = element_rect(fill = "white"))

ggsave("manuscript/img/corr-supp-m12.pdf",
       width = 7, height = 8)

##--- Figure S.3 ----

all_preds |>
  filter(cor == "M(3/2)") |>
  group_by(variable) |>
  mutate(mu_pred = as.numeric(scale(mu_pred))) |>
  ungroup() |>
  tidyr::pivot_longer(cols = c("haddad", "bolsonaro", "null_blank"),
                      names_to = "candidate",
                      values_to = "votes_pct") |>
  mutate(candidate = factor(candidate,
                            levels = c("haddad", "null_blank",
                                       "bolsonaro"),
                            labels = c("Haddad",
                                       "Null/Blank",
                                       "Bolsonaro"))) |>
  mutate(variable = factor(variable,
                           levels = c("log-trans. avg. income",
                                      "household density",
                                      "elder people %",
                                      "white people %",
                                      "PCA",
                                      "SPCA"),
                           labels = c("log(avg. income)",
                                      "Household density",
                                      "% of elder people",
                                      "% white people",
                                      "PCA",
                                      "SPCA"))) |>
  ggplot(data = _,
         aes(x = mu_pred,
             y = votes_pct)) +
  geom_point(alpha = .6) +
  geom_smooth(method = "loess",
              se     = TRUE,
              color  = 2) +
  geom_hline(yintercept = .5,
             lty = 2,
             lwd = .8) +
  scale_y_continuous(label = scales::percent,
                     limits = c(0, 1)) +
  facet_grid(variable ~ candidate) +
  ggpubr::stat_cor(aes(label = after_stat(sprintf("%.2f", r))),
                   geom = "label") +
  labs(x = NULL,
       y = "% of votes") +
  theme_bw() +
  theme(strip.background = element_rect(fill = "white"))

ggsave("manuscript/img/corr-supp-m32.pdf",
       width = 7, height = 8)

##--- Figure S.2 ----

all_preds |>
  filter(cor == "W") |>
  group_by(variable) |>
  mutate(mu_pred = as.numeric(scale(mu_pred))) |>
  ungroup() |>
  tidyr::pivot_longer(cols = c("haddad", "bolsonaro", "null_blank"),
                      names_to = "candidate",
                      values_to = "votes_pct") |>
  mutate(candidate = factor(candidate,
                            levels = c("haddad", "null_blank",
                                       "bolsonaro"),
                            labels = c("Haddad",
                                       "Null/Blank",
                                       "Bolsonaro"))) |>
  mutate(variable = factor(variable,
                           levels = c("log-trans. avg. income",
                                      "household density",
                                      "elder people %",
                                      "white people %",
                                      "PCA",
                                      "SPCA"),
                           labels = c("log(avg. income)",
                                      "Household density",
                                      "% of elder people",
                                      "% white people",
                                      "PCA",
                                      "SPCA"))) |>
  ggplot(data = _,
         aes(x = mu_pred,
             y = votes_pct)) +
  geom_point(alpha = .6) +
  geom_smooth(method = "loess",
              se     = TRUE,
              color  = 2) +
  geom_hline(yintercept = .5,
             lty = 2,
             lwd = .8) +
  scale_y_continuous(label = scales::percent,
                     limits = c(0, 1)) +
  facet_grid(variable ~ candidate) +
  ggpubr::stat_cor(aes(label = after_stat(sprintf("%.2f", r))),
                   geom = "label") +
  labs(x = NULL,
       y = "% of votes") +
  theme_bw() +
  theme(strip.background = element_rect(fill = "white"))

ggsave("manuscript/img/corr-supp-w.pdf",
       width = 7, height = 8)

##--- Figure 6 ----

all_preds |>
  filter(cor == "W") |>
  filter(variable == "PCA") |>
  ungroup() |>
  tidyr::pivot_longer(cols = c("haddad", "bolsonaro", "null_blank"),
                      names_to = "candidate",
                      values_to = "votes_pct") |>
  mutate(candidate = factor(candidate,
                            levels = c("haddad", "null_blank",
                                       "bolsonaro"),
                            labels = c("Haddad",
                                       "Null/Blank",
                                       "Bolsonaro"))) |>
  ggplot(data = _,
         aes(x = mu_pred,
             y = votes_pct)) +
  geom_point(alpha = .6) +
  geom_smooth(method = "loess",
              se     = TRUE,
              color  = 2) +
  geom_hline(yintercept = .5,
             lty = 2,
             lwd = .8) +
  scale_y_continuous(label = scales::percent,
                     limits = c(0, 1)) +
  facet_grid(. ~ candidate) +
  labs(x = "PC1",
       y = "% of votes") +
  theme_bw() +
  theme(strip.background = element_rect(fill = "white"))

w <- 7
h <- 7 * 2 / (1 + sqrt(5))

ggsave("manuscript/img/pc1_vs_votes.pdf",
       width = w,
       height = h * .6)

##--- correlation for text ----

##--- * Matern ----

all_preds |>
  filter(cor == "M(1/2)") |>
  filter(variable == "PCA") |>
  st_drop_geometry() |>
  select(mu_pred, haddad, null_blank, bolsonaro) |>  
  cor(method = "pearson")

all_preds |>
  filter(cor == "M(1/2)") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, haddad, method = "pearson")$conf.int)

all_preds |>
  filter(cor == "M(1/2)") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, null_blank, method = "pearson")$conf.int)

all_preds |>
  filter(cor == "M(1/2)") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, bolsonaro, method = "pearson")$conf.int)

##--- * Wendland ----

all_preds |>
  filter(cor == "W") |>
  filter(variable == "PCA") |>
  st_drop_geometry() |>
  select(mu_pred, haddad, null_blank, bolsonaro) |>  
  cor(method = "pearson")

all_preds |>
  filter(cor == "W") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, haddad, method = "pearson")$conf.int)

all_preds |>
  filter(cor == "W") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, null_blank, method = "pearson")$conf.int)

all_preds |>
  filter(cor == "W") |>
  filter(variable == "PCA") |>
  with(cor.test(mu_pred, bolsonaro, method = "pearson")$conf.int)
