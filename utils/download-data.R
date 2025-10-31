#' @title Download Census Track Shapefile
#'
#' @param UF state
#'
#' @export
get_ct_shp <- function(UF) {
  link_shp <- 'ftp://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_de_setores_censitarios__divisoes_intramunicipais/censo_2010/setores_censitarios_shp/'
  if(tolower(UF) == 'go') {
    shp <- 'go/go_setores%20_censitarios.zip'
  } else {
    shp <- sprintf('%s/%s_setores_censitarios.zip', tolower(UF), tolower(UF))  
  }
  
  temp_dir <- tempdir()
  
  dest_zip <- tempfile(pattern = 'shp_temp',
                       fileext = '.zip',
                       tempdir())
  file.create(dest_zip)
  
  download.file(paste0(link_shp, shp), 
                destfile = dest_zip)
  
  unzip(zipfile   = dest_zip, 
        exdir     = temp_dir, 
        junkpaths = T, 
        overwrite = T)
  
  shp_file <- grep(pattern = 'shp$', 
                   x       = list.files(path = temp_dir, full.names = T), 
                   value   = T)
  
  out <- sf::st_read(shp_file, 
                     quiet            = T,
                     options          = "ENCODING=WINDOWS-1252",
                     stringsAsFactors = F)
  
  out <- dplyr::mutate_if(
    .tbl       = out, 
    .predicate = is.factor, 
    .funs      = as.character
  )
  
  out <- dplyr::mutate_if(
    .tbl       = out, 
    .predicate = is.character, 
    .funs      = ~ tolower(iconv(x    = ., 
                                 from = 'UTF-8', 
                                 to   = 'ASCII//TRANSLIT'))
  )
  
  rm_files <- grep(pattern = '(shp|prj|shx|dbf)$', 
                   x       = list.files(path = temp_dir, full.names = T), 
                   value   = T)
  
  unlink(x = rm_files)
  
  return(out)
}

#' @title
#'
#' @param UF state
#'
#' @export
get_ibge2010 <- function(file_out, UF, return_data = FALSE) {
  link <- 'ftp://ftp.ibge.gov.br/Censos/Censo_Demografico_2010/Resultados_do_Universo/Agregados_por_Setores_Censitarios/'
  `%>%` <- magrittr::`%>%`
  
  if(!grepl(pattern = 'SP', x = UF)) {
    UF_link <- paste0(UF, '_20171016.zip')
  } else {
    if(grepl('Exceto', UF)) {
      UF_link <- 'SP_Exceto_a_Capital_20190207.zip'
    } else {
      UF_link <- 'SP_Capital_20190823.zip'
    }
  }
  
  # temp dir and file
  temp_dir <- tempdir()
  dest_zip <- file.path(temp_dir, UF_link)
  file.create(dest_zip)
  
  # download .zip file
  download.file(paste0(link, UF_link),
                destfile = dest_zip)
  
  # list files inside .zip file
  files <- unzip(zipfile   = dest_zip,
                 exdir     = temp_dir,
                 junkpaths = T,
                 overwrite = T, 
                 list      = T)[, 1]
  
  # desired files
  files_id <- grep(pattern = '(Basico|Pessoa01|Domicilio01|Entorno01|Pessoa03|Pessoa11|Pessoa12|Pessoa13).*csv$', 
                   x       = iconv(x    = files, 
                                   from = 'ISO-8859-1', 
                                   to   = 'ASCII//TRANSLIT'))
  
  # unzip desired files from .zip file
  unzip(zipfile   = dest_zip,
        exdir     = temp_dir,
        files     = files[files_id],
        junkpaths = T,
        overwrite = T)
  
  interest_files <- list.files(path       = temp_dir, 
                               pattern    = 'csv$',
                               full.names = T)
  
  if(UF == "ES"){
    system(sprintf("sed -i '244d' %s", interest_files[[1]]))
    system(sprintf("sed -i '118d' %s", interest_files[[1]]))
  }
  
  ##-- comment.char no fread nao funciona https://github.com/Rdatatable/data.table/issues/856
  out <- read.table(file             = interest_files[[1]],  
                    sep              = ";", 
                    dec              = ",", 
                    header           = TRUE, 
                    fill             = T,
                    fileEncoding     = ifelse(UF_link != "SP_Exceto_a_Capital_20190207.zip", "ISO-8859-15", "UTF-8"), 
                    quote            = "", 
                    comment.char     = "",
                    na.strings       = c("", " ","NA", NA), 
                    stringsAsFactors = FALSE, 
                    colClasses       = c('Cod_setor' = 'character')) %>%
    dplyr::rename_all(tolower) %>% 
    dplyr::select(cod_setor, cod_municipio, 
                  nome_do_municipio, 
                  v003:v004, v011, v012) %>%
    dplyr::mutate(cod_setor = as.character(cod_setor)) %>% 
    dplyr::mutate_if(is.numeric, tidyr::replace_na, replace = 0) %>% 
    dplyr::mutate_if(is.character, .funs = ~ gsub(pattern = '\\"', replacement = '', x = .)) %>% 
    dplyr::rename('dens_domiciliar' = 'v003',
                  'var_dens_dom'    = 'v004', 
                  'renda_media'     = 'v011',
                  'var_renda'       = 'v012') %>% 
    dplyr::full_join(y = {
      # Genero - masculino
      data.table::fread(text             = interest_files[[6]],
                        sep              = ';',
                        dec              = ',',
                        fill             = T,
                        stringsAsFactors = F, 
                        colClasses       = c('Cod_setor' = 'character')) %>% 
        dplyr::as_tibble() %>% 
        dplyr::mutate_at(.vars = dplyr::vars(dplyr::starts_with("V")), 
                         as.numeric) %>% 
        dplyr::mutate_if(is.numeric, 
                         tidyr::replace_na, replace = 0) %>% 
        dplyr::mutate(Cod_setor = as.character(Cod_setor),
                      homens    = V001) %>%
        dplyr::select(Cod_setor, homens) %>% 
        dplyr::rename('cod_setor' = 'Cod_setor') %>% 
        dplyr::left_join(y = {
          # Genero - Feminino
          data.table::fread(text             = interest_files[[7]],
                            sep              = ';',
                            dec              = ',',
                            fill             = T,
                            stringsAsFactors = F, 
                            colClasses       = c('Cod_setor' = 'character')) %>% 
            dplyr::as_tibble() %>% 
            dplyr::mutate_at(.vars = dplyr::vars(dplyr::starts_with("V")), 
                             as.numeric) %>%
            dplyr::mutate_if(is.numeric, tidyr::replace_na, replace = 0) %>%  
            dplyr::mutate(Cod_setor = as.character(Cod_setor),
                          mulheres  = V001) %>%
            dplyr::select(Cod_setor, mulheres) %>% 
            dplyr::rename('cod_setor' = 'Cod_setor')
        }, by = 'cod_setor') %>%
        dplyr::left_join(y = {
          # Genero - Tot
          data.table::fread(text             = interest_files[[8]],
                            sep              = ';',
                            dec              = ',',
                            fill             = T,
                            stringsAsFactors = F, 
                            colClasses       = c('Cod_setor' = 'character')) %>% 
            dplyr::as_tibble() %>% 
            dplyr::mutate_at(.vars = dplyr::vars(dplyr::starts_with("V")), 
                             as.numeric) %>% 
            dplyr::mutate_if(is.numeric, tidyr::replace_na, replace = 0) %>% 
            dplyr::mutate(Cod_setor = as.character(Cod_setor),
                          pop          = V001,
                          maior_5      = rowSums(.[grep('V039|V0[4-9][0-9]|V1[0-2][0-9]|V13[0-4]', names(.))], 
                                                 na.rm =T),
                          ate_25       = rowSums(.[grep('V022|V03[5-9]|V0[4-5][0-8]|V049', names(.))], 
                                                 na.rm =T),
                          de_25_ate_40 = rowSums(.[grep('V059|V06[0-9]|V07[0-3]', names(.))], 
                                                 na.rm =T),
                          de40_ate_55  = rowSums(.[grep('V07[4-9]|V08[0-8]', names(.))], 
                                                 na.rm =T),
                          maior_55     = rowSums(.[grep('V089|V09[0-9]|V1[0-2][0-9]|V13[0-4]', names(.))], 
                                                 na.rm =T)) %>% 
            dplyr::select(Cod_setor, pop, maior_5, ate_25, de_25_ate_40, de40_ate_55, maior_55) %>% 
            dplyr::rename('cod_setor' = 'Cod_setor')
        }, by = 'cod_setor') %>% 
        dplyr::left_join(y = {
          # alfabetizacao
          data.table::fread(text             = interest_files[[4]],
                            sep              = ';',
                            dec              = ',',
                            fill             = T,
                            stringsAsFactors = F, 
                            colClasses       = c('Cod_setor' = 'character')) %>% 
            dplyr::as_tibble() %>% 
            dplyr::mutate_at(.vars = dplyr::vars(dplyr::starts_with("V0")), 
                             as.numeric) %>%
            dplyr::mutate_if(is.numeric, tidyr::replace_na, replace = 0) %>%  
            dplyr::mutate(Cod_setor = as.character(Cod_setor)) %>%
            dplyr::mutate(analfabetos     = V001,
                          analf_jovens    = rowSums(.[grep('V00[2-9]|V01[0-5]', names(.))], na.rm =T),
                          analf_naojovens = V001 - analf_jovens) %>%
            dplyr::rename('cod_setor' = 'Cod_setor') %>% 
            dplyr::select(cod_setor, analfabetos, analf_jovens, analf_naojovens)
        }, by = 'cod_setor') %>% 
        dplyr::left_join(y = {
          # Raca
          data.table::fread(text             = interest_files[[5]],
                            sep              = ';',
                            dec              = ',',
                            fill             = T,
                            stringsAsFactors = F, 
                            colClasses       = c('Cod_setor' = 'character')) %>% 
            dplyr::as_tibble() %>% 
            dplyr::mutate_at(.vars = dplyr::vars(dplyr::starts_with("V")), 
                             as.numeric) %>% 
            dplyr::mutate_if(is.numeric, tidyr::replace_na, replace = 0) %>% 
            dplyr::mutate(Cod_setor = as.character(Cod_setor)) %>%
            dplyr::select(Cod_setor, V002:V006) %>% 
            dplyr::rename('cod_setor'     = 'Cod_setor',
                          'raca_branca'   = 'V002',
                          'raca_preta'    = 'V003',
                          'raca_amarela'  = 'V004',
                          'raca_parda'    = 'V005',
                          'raca_indigena' = 'V006')
        }, by = 'cod_setor')
    }, by = 'cod_setor') %>% 
    dplyr::select(cod_setor:var_renda, homens:raca_indigena) %>% 
    dplyr::left_join(y = {
      # domicilio
      data.table::fread(text             = interest_files[[2]],
                        sep              = ';',
                        dec              = ',',
                        fill             = T,
                        stringsAsFactors = F, 
                        colClasses       = c('Cod_setor' = 'character'), 
                        na.strings       = c('X', '\"X\"')) %>% 
        dplyr::transmute(
          cod_setor = Cod_setor,
          dom       = V002,
          pp_dom_np = (V008 + V009 + V010)/V002, # prop de dom nao proprios
          pp_dom_se = V046/V002 # prop de dom sem energia
        )
    }, by = 'cod_setor') %>% 
    dplyr::left_join(y = {
      # entorno
      data.table::fread(text             = interest_files[[3]],
                        sep              = ';',
                        dec              = ',',
                        fill             = T,
                        stringsAsFactors = F, 
                        colClasses       = c('Cod_setor' = 'character'),
                        na.strings       = c('X', '\"X\"')) %>% 
        dplyr::transmute(
          cod_setor = Cod_setor,
          dom_si    = V009 + V011 + V013, # domi sem lum publica - entorno
          dom_sp    = V015 + V017 + V019, # domi sem pavimentacao
          dom_sa    = V045 + V047 + V049  # domi sem arborizacao
        )
    }, by = 'cod_setor')
  
  # read/manipulate
  out <- out %>% 
    dplyr::mutate(pp_mulheres   = mulheres/ifelse(pop != 0, pop, 1),
                  pp_jovens     = ate_25/ifelse(pop != 0, pop, 1),
                  pp_idosos     = maior_55/ifelse(pop != 0, pop, 1),
                  tx_alfab      = 1 - analfabetos/ifelse(maior_5 != 0, maior_5, 1),
                  pp_brancos    = raca_branca/ifelse(pop != 0, pop, 1),
                  pp_pretos     = raca_preta/ifelse(pop != 0, pop, 1),
                  pp_amarela    = raca_amarela/ifelse(pop != 0, pop, 1),
                  pp_parda      = raca_parda/ifelse(pop != 0, pop, 1),
                  pp_indigena   = raca_indigena/ifelse(pop != 0, pop, 1),
                  pp_dom_si     = dom_si/dom,
                  pp_dom_sp     = dom_sp/dom,
                  pp_dom_sa     = dom_sa/dom
    )
  
  unlink(list.files(path = temp_dir, pattern = '(csv|xls|zip)$', full.names = T))
  
  names(out)[1:3] <- c("cd_setor", "cd_municipio", "nm_municipio")
  saveRDS(object = out, file = file_out)
  
  if(return_data){
    return(out)  
  } else{
    return(sprintf("The data is stored in %s", file_out))
  }
}

#' @title Download data in cache
#' 
#' @description Download wrapper to use just in case that the data is not yet available in the cache path 
#' 
#' @param x File to download
#' @param cache_folder Folder with the cacched files..
#' @param force Should I force a new download even if the cache contains this dataset? TRUE or FALSE.
download_cache <- function(x, cache_folder, force = FALSE) {
  file_cache <- sprintf("%s/%s", cache_folder, basename(x))
  
  if(!file.exists(file_cache) | force) download.file(url = x, destfile = file_cache)
  
  return(file_cache)
}

#' @title Unzip data in cache
#' 
#' @description Unzip wrapper to use just in case that the data is not yet available in the cache path
#' 
#' @param x File to unzip
#' @param cache_folder Folder with the cacched files..
#' @param force Should I force a new download even if the cache contains this dataset? TRUE or FALSE.
unzip_cache <- function(file, cache_folder, force = FALSE) {
  file_cache <- str_replace_all(string = basename(file), pattern = ".zip", replacement = ".csv")
  file_cache <- sprintf("%s/csv/%s", cache_folder, file_cache)
  
  dir_out <- sprintf("%s/csv", cache_folder)
  dir_temp <- tempdir()
  unlink(x = dir_temp, recursive = TRUE)
  
  if(!file.exists(file_cache) | force) unzip(zipfile = file, exdir = dir_temp)
  file_dir <- list.files(path = dir_temp, pattern = ".csv|.txt", full.names = TRUE)
  
  file.copy(from = file_dir, to = file_cache, overwrite = TRUE)
  unlink(x = dir_temp, recursive = TRUE)
  
  return(file_cache)
}


#' @title Turn the first row into the header
#' 
#' @description Turn the first row into the header
firstrow2header <- function(df) {
  column_names <- make.names(df[1, ])
  
  df <- df[-1, ]
  if(!is.data.frame(df)) df <- as.data.frame(df)
  names(df) <- column_names
  
  return(df)
}

#' @title Make sure lat long is at a specific polygon
#' 
#' @description Make sure lat long is at a specific polygon
lat_long_in_poly <- function(long, lat, sf_poly) {
  df_coords <- st_as_sf(x = data.frame(long = long,
                                       lat = lat), 
                        coords = c("long", "lat"),
                        crs = st_crs(sf_poly)$proj4string)
  
  inside_poly <- sp::over(as(df_coords, "Spatial"), as(sf_poly, "Spatial"))
  pos_poly <- which(inside_poly == 1)[1]
  
  if(!is.na(pos_poly)){
    long <- long[pos_poly]
    lat <- lat[pos_poly]
    
    status <- "OK"
  } else{
    long <- NA
    lat <- NA
    
    status <- "NOT OK"
  }
  
  return(list(lat = lat, long = long, status = status))
}

en2pt <- function(word, case) {
  word <- tolower(word)
  pt_word <- switch(word,
                    "councillor" = "vereador",
                    "mayor" = "prefeito",
                    "state deputy" = "deputado estadual",
                    "federal deputy" = "deputado federal",
                    "senator" = "senador",
                    "governor" = "governador",
                    "president" = "presidente")  
  
  if(case == "upper") pt_word <- toupper(pt_word)
  
  return(pt_word)
}

