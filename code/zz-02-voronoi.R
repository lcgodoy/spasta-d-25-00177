library(dplyr)
library(sf)

set.seed(123)

##-- ibge data ----
if(!file.exists('data/ibgge/mg_ibge_shp.rds')) {
  source('code/zz-01-download-ibge.R')
}
mg_ibge <- readRDS('data/ibge/mg_ibge_shp.rds')

##-- tse data ----
mg_tse <- readRDS('data/votes/mg_georref_votes.rds')
mg_tse <- sf::st_as_sf(mg_tse,
                       coords = c("longitude", "latitude"), 
                       crs = 4326)

rm(list = ls(pattern = '^[^mg]'))
rm(list = ls(pattern = '^get'))
gc(full = TRUE)
  
##-- set ibge crs ----

mg_ibge <- mg_ibge %>%
  mutate(cd_municipio = substr(x = cd_municipio, start = 1, stop = 6)) %>% 
  # st_simplify(dTolerance = 10) %>% # makes spatial operations faster
  st_transform(crs = 4326) # WGS84 - crs used by google services

##-- test over small cities ----

# variables of interest
list_variables <- list(
  'pop' = c('renda_media', 'dens_domiciliar', 
            'tx_alfab', 'pp_jovens', 'pp_idosos',
            'pp_brancos', 'pp_pretos', 'pp_amarela',
            'pp_indigena', 'pp_parda', 'pp_mulheres'),
  'dom' = c('pp_dom_si', 'pp_dom_sp', 'pp_dom_sa', 'pp_dom_se',
            'pp_dom_np')
)

##--- vdl over all cities ----
cd_cities <- unique(mg_tse$cd_ibge)

RhpcBLASctl::omp_set_num_threads(1)
all_vor <- parallel::mclapply(cd_cities, 
                              function(cod_mun, tse_dt, ibge_dt, list_vars) {
                                tryCatch(expr  = {
                                  tse_dt <- dplyr::filter(tse_dt, cd_ibge == cod_mun)
                                  ibge_dt <- dplyr::filter(ibge_dt, cd_municipio == cod_mun)
                                  
                                  vdl::vdl(coords_sf = tse_dt, 
                                           areal_sf  = ibge_dt, 
                                           id_coords = "zon_sec_char", 
                                           list_vars = list_vars, 
                                           show_warning = FALSE)
                                }, 
                                error = function(e) {
                                  return(NA)
                                })
                              }, 
                              tse_dt = mg_tse, ibge_dt = mg_ibge,
                              list_vars = list_variables, 
                              mc.preschedule = FALSE, mc.silent = TRUE, mc.cores = 7L,
                              mc.cleanup = TRUE)

vor_mg <- do.call(what = sf:::rbind.sf, all_vor)

##---- get perc votes ----

get_tot_votes <- function(.data) {
  .data <- sf::st_set_geometry(.data, NULL)
  rowSums(.data[grep('bolsonaro|haddad|nulo|branco$', names(.data))], na.rm = TRUE)
}

votes_vars <- grep('bolsonaro|haddad|nulo|branco$', names(vor_mg))

vor_mg <- vor_mg %>% 
  mutate(tot_votes = get_tot_votes(.)) %>%
  mutate_at(votes_vars, .funs = list(pc = ~ ./tot_votes))

saveRDS(object = vor_mg, file = 'data/votes/mg_voro.rds')
