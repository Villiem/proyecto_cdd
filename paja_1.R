enigh <- function (year = NA, datos = "", formato = "dbf", extdir = "")
{
  valid_years <- c(2016,2018, 2020, 2022, 2024)
  if (is.na(year) || !year %in% valid_years) {
    stop("El year debe ser ", paste(valid_years, collapse = ", "))
  }
  if (datos == "") {
    stop("El parámetro 'datos' es obligatorio")
  }
  link.base = "https://www.inegi.org.mx/contenidos/programas/enigh/nc/"
  link = paste0(link.base, year, "/microdatos/enigh", year,
                "_ns_", datos, "_", formato, ".zip")
  print(link)
  temp.enigh = base::tempfile()
  utils::download.file(link, temp.enigh)
  if (extdir == "") {
    extdir = tempfile()
  }
  unzipped_files = utils::unzip(temp.enigh, junkpaths = TRUE,
                                exdir = extdir)
  if (length(unzipped_files) == 0) {
    stop("No se encontraron archivos en el ZIP")
  }
  else if (length(unzipped_files) == 1) {
    data = rio::import(unzipped_files[1])
  }
  else {
    message("Se encontraron múltiples archivos. Importando el primero...")
    data = rio::import(unzipped_files[1])
  }
  return(data)
}

enigh_2016 <- enigh(year = 2016, 'concentradohogar', formato = 'sav', extdir = './data')


descarga_archivo <- function(link, extdir = ''){
  print(link)
  temp.enigh = base::tempfile()
  utils::download.file(link, temp.enigh)
  if (extdir == "") {
    extdir = tempfile()
  }
  unzipped_files = utils::unzip(temp.enigh, junkpaths = TRUE,
                                exdir = extdir)
  if (length(unzipped_files) == 0) {
    stop("No se encontraron archivos en el ZIP")
  }
  else if (length(unzipped_files) == 1) {
    data = rio::import(unzipped_files[1])
  }
  else {
    message("Se encontraron múltiples archivos. Importando el primero...")
    data = rio::import(unzipped_files[1])
  }
  return(data)
}
descarga_archivo('https://www.inegi.org.mx/contenidos/programas/mmsi/2016/microdatos/mmsi2016_bases_sav.zip')
