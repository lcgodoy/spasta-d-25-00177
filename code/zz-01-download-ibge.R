library(data.table)

UF <- "MG"

link <- 'ftp://ftp.ibge.gov.br/Censos/Censo_Demografico_2010/Resultados_do_Universo/Agregados_por_Setores_Censitarios/'

if(!grepl(pattern = 'SP', x = UF)) {
  UF_link <- paste0(UF, '_20171016.zip')
} else {
  if(grepl('Exceto', UF)) {
    UF_link <- 'SP_Exceto_a_Capital_20190207.zip'
  } else {
    UF_link <- 'SP_Capital_20190823.zip'
  }
}

## temp dir and file
temp_dir <- tempdir()
dest_zip <- file.path(temp_dir, UF_link)
file.create(dest_zip)

## download .zip file
download.file(paste0(link, UF_link),
              destfile = dest_zip)

## list files inside .zip file
files <- unzip(zipfile   = dest_zip,
               exdir     = temp_dir,
               junkpaths = TRUE,
               overwrite = TRUE, 
               list      = TRUE)[, 1]

## desired files
files_id <- grep(pattern = '(Basico|Pessoa01|Domicilio01|Entorno01|Pessoa03|Pessoa11|Pessoa12|Pessoa13).*csv$', 
                 x       = iconv(x    = files, 
                                 from = 'ISO-8859-1', 
                                 to   = 'ASCII//TRANSLIT'))

                                        # unzip desired files from .zip file
unzip(zipfile   = dest_zip,
      exdir     = temp_dir,
      files     = files[files_id],
      junkpaths = TRUE,
      overwrite = TRUE)

interest_files <- list.files(path       = temp_dir, 
                             pattern    = 'csv$',
                             full.names = TRUE)

if(UF == "ES"){
  system(sprintf("sed -i '244d' %s", interest_files[[1]]))
  system(sprintf("sed -i '118d' %s", interest_files[[1]]))
}

##-- comment.char no fread nao funciona https://github.com/Rdatatable/data.table/issues/856
out <- read.table(file             = interest_files[[1]],  
                  sep              = ";", 
                  dec              = ",", 
                  header           = TRUE, 
                  fill             = TRUE,
                  fileEncoding     = ifelse(UF_link != "SP_Exceto_a_Capital_20190207.zip", "ISO-8859-15", "UTF-8"), 
                  quote            = "", 
                  comment.char     = "",
                  na.strings       = c("", " ","NA", NA), 
                  stringsAsFactors = FALSE, 
                  colClasses       = c('Cod_setor' = 'character'))

data.table::setDT(out)

data.table::setnames(out, old = names(out), new = tolower(names(out)))

out_vars <- c("cod_setor", "cod_municipio",
              "nome_do_municipio", "situacao_setor",
              "v003", "v004", "v009", "v010")

nil_vars <- names(out)[! names(out) %in% out_vars]

out[, cod_setor := as.character(cod_setor)]
out[, cod_municipio := as.character(cod_municipio)]
out[, situacao_setor := as.character(situacao_setor)]

for(i in nil_vars) data.table::set(x = out, j = i, value = NULL)

num_vars <- names(out)[which(sapply(out, is.numeric))]

out[, (num_vars) := lapply(.SD, \(x) nafill(x = x, "const", fill = 0)),
    .SDcols = num_vars]

char_vars <- names(out)[which(sapply(out, Negate(is.numeric)))]

out[, (char_vars) := lapply(.SD, \(x) gsub(pattern = '\\"', replacement = '', x = x)),
    .SDcols = char_vars]

data.table::setnames(out, old = c("v003", "v004", "v009", "v010"),
                     new = c("dens_domiciliar", "var_dens_dom",
                             "renda_media", "var_renda"))

tbl_h <-
    data.table::fread(
                    text             = interest_files[[6]],
                    sep              = ';',
                    dec              = ',',
                    fill             = TRUE,
                    stringsAsFactors = FALSE, 
                    colClasses       = c('Cod_setor' = 'character')
                )

data.table::setnames(tbl_h, old = names(tbl_h),
                     new = tolower(names(tbl_h)))

tbl_h[, `:=`(cod_setor = as.character(cod_setor),
             homens    = v001)]

nil_vars <- names(tbl_h)[! names(tbl_h) %in% c("cod_setor", "homens")]

tbl_h[, (nil_vars) := NULL]

out <- merge(out, tbl_h, by = "cod_setor", all = TRUE)

## out[, homens := nafill(homens, "const", 0)]

rm(tbl_h); gc(full = TRUE)

tbl_m <-
  data.table::fread(text             = interest_files[[7]],
                    sep              = ';',
                    dec              = ',',
                    fill             = TRUE,
                    stringsAsFactors = FALSE, 
                    colClasses       = c('Cod_setor' = 'character'))

data.table::setnames(tbl_m, old = names(tbl_m),
                     new = tolower(names(tbl_m)))

tbl_m[, `:=`(cod_setor = as.character(cod_setor),
             mulheres  = v001)]

nil_vars <- names(tbl_m)[! names(tbl_m) %in% c("cod_setor", "mulheres")]

tbl_m[, (nil_vars) := NULL]

## tbl_m[, mulheres := nafill(mulheres, "const", 0)]

out <- merge(out, tbl_m, by = "cod_setor", all = TRUE)

rm(tbl_m); gc(full = TRUE)

tbl_a <-
  data.table::fread(text             = interest_files[[8]],
                    sep              = ';',
                    dec              = ',',
                    fill             = TRUE,
                    stringsAsFactors = FALSE, 
                    colClasses       = c("Cod_setor" = "character"))

data.table::setnames(tbl_a, old = names(tbl_a), new = tolower(names(tbl_a)))

ages <- matrix(c(1, 1:12 / 12, 2:100), ncol = 1)
vars_age <- sprintf("v%s", formatC(x = 23:134, width = 3,
                                   flag = "0"))
counts <- tbl_a[, ..vars_age]

counts[, (vars_age) := lapply(.SD, as.numeric),
       .SDcols = vars_age]

counts[, (vars_age) := lapply(.SD,
                              \(x) data.table::nafill(x = x, type = "const",
                                                      fill = 0)),
       .SDcols = vars_age]

counts <- as.matrix(counts)

sum_age    <- as.numeric(counts %*% ages)
sum_age_sq <- as.numeric(counts %*% (ages^2))

tbl_a[, (c("v022", vars_age)) := lapply(.SD, as.numeric),
      .SDcols = c("v022", vars_age)]

tbl_a[, (c("v022", vars_age)) := lapply(.SD,
                                        \(x) data.table::nafill(x = x, type = "const",
                                                                fill = 0)),
      .SDcols = c("v022", vars_age)]

## pop1 = total of residents (used for race, and age)
## pop2 = total of residents living in houses (used for literacy rate)
tbl_a[, `:=`(cod_setor = as.character(cod_setor),
             pop       = data.table::nafill(as.numeric(v001),
                                            "const", 0))]

tbl_a[, avg_age := sum_age / pop]

tbl_a[, var_age := (sum_age_sq / pop) - (avg_age * avg_age)]

## maior_5 <- paste0("v", formatC(x = 39:134, width = 3,
##                                flag = "0"))
maior_10 <- paste0("v", formatC(x = 45:134, width = 3,
                                flag = "0"))
menor_25 <- paste0("v", formatC(x = c(22, 35:58), width = 3,
                                flag = "0"))
de_25_ate_40 <- paste0("v", formatC(x = 59:73, width = 3,
                                    flag = "0"))
de40_ate_55 <- paste0("v", formatC(x = 74:88, width = 3,
                                   flag = "0"))
maior_55 <- paste0("v", formatC(x = 89:134, width = 3,
                                flag = "0"))
maior_60 <- paste0("v", formatC(x = 89:134, width = 3,
                                flag = "0"))
maior_70 <- paste0("v", formatC(x = 104:134, width = 3,
                                flag = "0"))
voting_age <- paste0("v", formatC(x = 52:104, width = 3,
                                  flag = "0"))

tbl_a[, maior_10      := rowSums(.SD), .SDcols = maior_10]
tbl_a[, menor_25      := rowSums(.SD), .SDcols = menor_25]
tbl_a[, de_25_ate_40  := rowSums(.SD), .SDcols = de_25_ate_40]
tbl_a[, de_40_ate_55  := rowSums(.SD), .SDcols = de40_ate_55]
tbl_a[, maior_55 := rowSums(.SD), .SDcols = maior_55]
tbl_a[, maior_60 := rowSums(.SD), .SDcols = maior_60]
tbl_a[, maior_70 := rowSums(.SD), .SDcols = maior_70]

nil_vars <- names(tbl_a)[! names(tbl_a) %in% c("cod_setor", "pop",
                                               "avg_age", "var_age",
                                               "maior_10", "menor_25",
                                               "de_25_ate_40",
                                               "maior_55", "de_40_ate_55",
                                               "maior_60", "maior_70")]

tbl_a[, (nil_vars) := NULL]

out <- merge(out, tbl_a, by = "cod_setor", all = TRUE)

rm(tbl_a); gc()

tbl_txa <- data.table::fread(text             = interest_files[[4]],
                             sep              = ';',
                             dec              = ',',
                             fill             = TRUE,
                             stringsAsFactors = FALSE, 
                             colClasses       = c('Cod_setor' = 'character'))

data.table::setnames(tbl_txa, old = names(tbl_txa),
                     new = tolower(names(tbl_txa)))

alfab_10 <- paste0("v", formatC(x = 79:85, width = 3,
                                flag = "0"))

tbl_txa[, (alfab_10) := lapply(.SD, as.numeric),
        .SDcols = alfab_10]

tbl_txa[, (alfab_10) := lapply(.SD,
                               \(x) data.table::nafill(x = x, type = "const",
                                                       fill = 0)),
        .SDcols = alfab_10]

tbl_txa[, alfab_10 := rowSums(.SD), .SDcols = alfab_10]

nil_vars <- names(tbl_txa)[! names(tbl_txa) %in% c("cod_setor", "alfab_10")]

tbl_txa[, (nil_vars) := NULL]

out <- merge(out, tbl_txa, by = "cod_setor", all = TRUE)

rm(tbl_txa); gc()

tbl_r <-
    data.table::fread(text             = interest_files[[5]],
                      sep              = ';',
                      dec              = ',',
                      fill             = TRUE,
                      stringsAsFactors = FALSE, 
                      colClasses       = c('Cod_setor' = 'character'))

data.table::setnames(tbl_r, old = names(tbl_r),
                     new = tolower(names(tbl_r)))

num_vars <- sprintf("v%s",
                    formatC(x = 2:6, width = 3,
                            flag = "0"))

tbl_r[, (num_vars) := lapply(.SD, as.numeric),
      .SDcols = num_vars]

tbl_r[, (num_vars) := lapply(.SD,
                             \(x) data.table::nafill(x = x, type = "const",
                                                     fill = 0)),
      .SDcols = num_vars]

data.table::setnames(tbl_r, old = num_vars,
                     new = sprintf("raca_%s",
                                   c("branca", "preta", "amarela",
                                     "parda", "indigena")))

nil_vars <- names(tbl_r)[! names(tbl_r) %in% c("cod_setor",
                                               sprintf("raca_%s",
                                                       c("branca", "preta", "amarela",
                                                         "parda", "indigena")))]

tbl_r[, (nil_vars) := NULL]

out <- merge(out, tbl_r, by = "cod_setor", all = TRUE)

rm(tbl_r); gc()

## these are infra-structure variables

## dplyr::select(cod_setor:var_renda, homens:raca_indigena) %>% 
## dplyr::left_join(y = {
##                                       # domicilio
##   data.table::fread(text             = interest_files[[2]],
##                     sep              = ';',
##                     dec              = ',',
##                     fill             = T,
##                     stringsAsFactors = F, 
##                     colClasses       = c('Cod_setor' = 'character'), 
##                     na.strings       = c('X', '\"X\"')) %>% 
##     dplyr::transmute(
##              cod_setor = Cod_setor,
##              dom       = V002,
##              pp_dom_np = (V008 + V009 + V010)/V002, # prop de dom nao proprios
##              pp_dom_se = V046/V002 # prop de dom sem energia
##            )
## }, by = 'cod_setor') %>% 
## dplyr::left_join(y = {
##                                       # entorno
##   data.table::fread(text             = interest_files[[3]],
##                     sep              = ';',
##                     dec              = ',',
##                     fill             = T,
##                     stringsAsFactors = F, 
##                     colClasses       = c('Cod_setor' = 'character'),
##                     na.strings       = c('X', '\"X\"')) %>% 
##     dplyr::transmute(
##              cod_setor = Cod_setor,
##              dom_si    = V009 + V011 + V013, # domi sem lum publica - entorno
##              dom_sp    = V015 + V017 + V019, # domi sem pavimentacao
##              dom_sa    = V045 + V047 + V049  # domi sem arborizacao
##            )
## }, by = 'cod_setor')

## read/manipulate
out[, `:=`(prop_women  = mulheres / pop,
           prop_young  = menor_25 / pop,
           prop_elder  = maior_60 / pop,
           illit_rate  = 1 - (alfab_10 / maior_10),
           prop_white  = raca_branca / pop,
           prop_black  = raca_preta / pop,
           prop_native = raca_indigena / pop)]


unlink(list.files(path = temp_dir, pattern = '(csv|xls|zip)$',
                  full.names = TRUE))

nil_vars <- names(out)[! (grepl("^prop", names(out)) |
                          names(out) %in% c("cod_setor",
                                            "cod_municipio",
                                            "nome_do_municipio",
                                            "situacao_setor", "pop",
                                            "illit_rate",
                                            "renda_media", "var_renda",
                                            "dens_domiciliar", "var_dens_dom",
                                            "avg_age", "var_age"))]

out[, (nil_vars) := NULL]

data.table::setnames(x = out,
                     old = c("cod_setor", "cod_municipio",
                             "nome_do_municipio",
                             "dens_domiciliar", "var_dens_dom",
                             "renda_media", "var_renda"),
                     new = c("cd_setor", "cd_municipio",
                             "nm_municipio", "hh_density",
                             "var_hhd", "avg_income",
                             "var_income"))

saveRDS(object = out,
        file   = "data/ibge/mg_ibge.rds")

source("utils/download-data.R")

ibge_shp <- get_ct_shp(UF = "MG")

ibge_shp <- ibge_shp[, c("CD_GEOCODI", "TIPO")]

names(ibge_shp) <- tolower(names(ibge_shp))

names(ibge_shp)[1] <- "cd_setor"

out <- merge(
    x = ibge_shp,
    y = out,
    by = 'cd_setor',
    all.x = TRUE
)

saveRDS(out, file = 'data/ibge/mg_ibge_shp.rds')

out_bh <-
    out[which(out$nm_municipio == "BELO HORIZONTE"), ]

saveRDS(out_bh, file = 'data/ibge/bh.rds')
