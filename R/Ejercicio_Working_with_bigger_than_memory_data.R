
# Ejercicio 2

# El ejercicio fue realizado con IA

library(duckdb)
library(arrow)
library(geoarrow)   
library(dplyr)

# Parametros 
url <- "https://data-emf.creaf.cat/public/parquet/stations_data_historical/meteo_stations_2000_2024.parquet"

# Como se ha visto que hay dos maneras de escribir Ourense se incluyen para no dejar datos sin incluir
provincias <- c("OURENSE", "Ourense")
anio <- 2020

prov_sql <- paste(sprintf("'%s'", provincias), collapse = ", ")

options(timeout = 600)# esta opcion es para reducir el tiempo


# duckdb leyendo el fichero en remoto

run_duckdb_remoto <- function() {
  con <- dbConnect(duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE))   
  dbExecute(con, "INSTALL httpfs; LOAD httpfs;") 
  consulta <- sprintf("
    SELECT station_name,
           AVG(MeanTemperature)      AS temp_media,
           MIN(MinTemperature)       AS temp_min,
           MAX(MaxTemperature)       AS temp_max,
           AVG(MeanRelativeHumidity) AS hr_media,
           SUM(Precipitation)        AS precip_total,
           COUNT(*)                  AS n_dias
    FROM read_parquet('%s')
    WHERE station_province IN (%s) AND year = %d
    GROUP BY station_name
    ORDER BY station_name", url, prov_sql, anio)
  dbGetQuery(con, consulta)
}


# descargar el fichero y consultarlo con duckdb en local

run_duckdb_local <- function() {
  fichero <- file.path(tempdir(), "meteo_duckdb.parquet")
  if (file.exists(fichero)) file.remove(fichero)
  download.file(url, fichero, mode = "wb", quiet = TRUE)  
  con <- dbConnect(duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE))
  consulta <- sprintf("
    SELECT station_name,
           AVG(MeanTemperature)      AS temp_media,
           MIN(MinTemperature)       AS temp_min,
           MAX(MaxTemperature)       AS temp_max,
           AVG(MeanRelativeHumidity) AS hr_media,
           SUM(Precipitation)        AS precip_total,
           COUNT(*)                  AS n_dias
    FROM read_parquet('%s')
    WHERE station_province IN (%s) AND year = %d
    GROUP BY station_name
    ORDER BY station_name", fichero, prov_sql, anio)
  dbGetQuery(con, consulta)
}


# descargar el fichero y leerlo con arrow en local

run_arrow_local <- function() {
  fichero <- file.path(tempdir(), "meteo_arrow.parquet")
  if (file.exists(fichero)) file.remove(fichero)
  download.file(url, fichero, mode = "wb", quiet = TRUE)  
  open_dataset(fichero) |>
    filter(station_province %in% provincias, year == anio) |>
    group_by(station_name) |>
    summarise(
      temp_media   = mean(MeanTemperature, na.rm = TRUE),
      temp_min     = min(MinTemperature, na.rm = TRUE),
      temp_max     = max(MaxTemperature, na.rm = TRUE),
      hr_media     = mean(MeanRelativeHumidity, na.rm = TRUE),
      precip_total = sum(Precipitation, na.rm = TRUE),
      n_dias       = n()
    ) |>
    arrange(station_name) |>
    collect()
}

# lectura sf en local

run_sf_local <- function() {
  fichero <- file.path(tempdir(), "meteo_sf.parquet")
  if (file.exists(fichero)) file.remove(fichero)
  download.file(url, fichero, mode = "wb", quiet = TRUE)
  sf::st_read(fichero, quiet = TRUE) |>          
    dplyr::filter(station_province %in% provincias, year == anio) |>
    dplyr::group_by(station_name) |>
    dplyr::summarise(
      temp_media   = mean(MeanTemperature, na.rm = TRUE),
      temp_min     = min(MinTemperature, na.rm = TRUE),
      temp_max     = max(MaxTemperature, na.rm = TRUE),
      hr_media     = mean(MeanRelativeHumidity, na.rm = TRUE),
      precip_total = sum(Precipitation, na.rm = TRUE),
      n_dias       = dplyr::n()
    ) |>
    sf::st_drop_geometry()  
}


# -- BENCHMARK

cat(" duckdb REMOTO ")
t1 <- system.time(res1 <- run_duckdb_remoto())
print(t1)

cat(" duckdb LOCAL ")
t2 <- system.time(res2 <- run_duckdb_local())
print(t2)

cat(" arrow LOCAL ")


t3 <- system.time(res3 <- run_arrow_local())
print(t3)

# cat(" sf LOCAL ")
# t4 <- system.time(res4 <- run_sf_local())
# print(t4)

# Resumen comparativo de tiempos (segundos de reloj = "elapsed")
tiempos <- data.frame(
  metodo  = c("duckdb_remoto", "duckdb_local", "arrow_local" ),
  segundos = c(t1["elapsed"], t2["elapsed"], t3["elapsed"])
)
cat("RESUMEN DE TIEMPOS")
print(tiempos, row.names = FALSE)

# TUVE QUE PARAR EL PROCESO PARA EL CUARTO METODO PORQUE MI ORDENADOR COLAPSABA,
# POR LO QUE ASUMO QUE ESTE ES EL METODO QUE MAS TIEMPO TARDA