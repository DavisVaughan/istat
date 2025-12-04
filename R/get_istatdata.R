#' Download data set by id (source: IstatData)
#'
#' @description
#' Download data sets from IstatData (new ISTAT provider). Alternatively, use get_i_stat to download data sets from I.Stat (old ISTAT provider).
#' The parameters "id_dataset" to download the data sets can be found using list_istatdata function or search_istatdata function.
#'
#' @usage get_istatdata(id_dataset,
#'                      start_period = NULL,
#'                      end_period = NULL,
#'                      recent = FALSE,
#'                      csv = FALSE,
#'                      xlsx = FALSE,
#'                      lang = "both",
#'                      cache = TRUE,
#'                      update_cache=FALSE,
#'                      compress_file = TRUE,
#'                      cache_dir = "cache_dir")
#' @param id_dataset Data set id.
#' @param start_period Time value for the start (NULL by default).
#' @param end_period Time value for the end (NULL bu default).
#' @param recent FALSE by default, if TRUE, the function retrieves data from last 10 years.
#' @param csv FALSE by default, if TRUE, the function saves the data set to directory as .csv.
#' @param xlsx FALSE by default, if TRUE, the function saves the data set to directory as .xlsx.
#' @param lang Language parameter for labels ("ita" for Italian, "eng" for English).
#' @param cache TRUE by default. If FALSE, the function retrieve the data set without caching.
#' @param update_cache FALSE by default. If TRUE, the cache is updated.
#' @param compress_file TRUE by default. It compresses the RDS file in caching.
#' @param cache_dir By default it saves the cache directory into the current working directory.
#'
#' @return It returns data set as data.frame. It can be saved to environment or as .csv/.xlsx.
#' @importFrom rsdmx readSDMX
#' @export
#'
#' @note
#' Downloading may take some time. Future versions will speed up the process.
#' @examples \dontrun{get_istatdata("12_60_DF_DCCV_CONSACQUA_2" , 
#'                                   start_period = 2015, 
#'                                   end_period = 2018, 
#'                                   cache = FALSE)}
get_istatdata <-  function(id_dataset,
                           start_period=NULL,
                           end_period=NULL,
                           recent=FALSE,
                           csv=FALSE,
                           xlsx=FALSE,
                           lang="both",
                           cache = TRUE,
                           update_cache=FALSE,
                           compress_file = TRUE,
                           cache_dir = "cache_dir") {


  if (cache && !dir.exists(cache_dir)) {
    dir.create(cache_dir)
  }

  query <- list(
    id_dataset = id_dataset,
    start_period = start_period,
    end_period = end_period,
    recent = recent,
    lang = lang
  )

  query_hash <- digest::digest(query, algo = "md5")


  cache_file <- file.path(cache_dir, paste0(query_hash, ".rds"))


  if (cache && file.exists(cache_file) && !update_cache) {
    message("Reading from cache: ", cache_file)
    dati <- readRDS(cache_file)
    return(dati)
  }

  if (!curl::has_internet()) {
    message(
      "No Internet connection available."
    )
    return(invisible(NULL))
  }

  if(!is.null(start_period) &!is.null(end_period) &isTRUE(recent)){
    stop("Use recent = TRUE for data from last 10 years.")

  } else if(is.null(start_period) & is.null(end_period) & isFALSE(recent)){
    result <- try({
      dati = readSDMX(providerId = "ISTAT", resource = "data",
                      flowRef    = id_dataset,
                      dsd        = TRUE)
      dati=as.data.frame(dati,labels=T)
    }, silent = FALSE)

  } else if(!is.null(start_period) & !is.null(end_period)){
    result <- try({
      dati = readSDMX(providerId = "ISTAT", resource = "data",
                      flowRef = id_dataset,
                      dsd = TRUE, start=start_period, end=end_period)
      dati=as.data.frame(dati,labels=T)
    }, silent = FALSE)

  } else if(is.null(start_period) & is.null(end_period) & isTRUE(recent)){
    result <- try({
      dati = readSDMX(providerId = "ISTAT", resource = "data",
                      flowRef = id_dataset,
                      dsd   = TRUE,
                      start = as.numeric(format(Sys.Date(), "%Y"))-10,
                      end   = as.numeric(format(Sys.Date(), "%Y")))
      dati=as.data.frame(dati,labels=T)
    }, silent = FALSE)
  }
  
  if (inherits(result, "try-error")) {
    message(
      "Unable to retrieve dataset '", id_dataset, "' from esploradati.istat.it. ",
      "The dataset may not exist, may have changed, or the service may be temporarily unavailable."
    )
    return(invisible(NULL))
  }

  if (lang == "ita") {
    dati <- dati[, !grepl("\\.en$", names(dati))]
  } else if (lang == "eng") {
    dati <- dati[, !grepl("\\.it$", names(dati))]
  }

  if (cache) {
    if (update_cache || !file.exists(cache_file)) {
      saveRDS(dati, file = cache_file, compress = compress_file)
      message("Data cached at: ", cache_file)
    }
  }

  if (isTRUE(csv) & isTRUE(xlsx)){
    stop("Choose csv OR xlsx")
  }else if (isTRUE(xlsx)){
    write_xlsx(dati, "Dataset.xlsx")
  }else if (isTRUE(csv)){
    write.csv(dati, "Dataset.csv")
  }

  return(dati)
}


