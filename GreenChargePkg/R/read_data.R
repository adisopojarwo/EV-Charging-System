#' Membaca Data Transaksi
#'
#' Fungsi untuk membaca file transaksi EV Charging.
#'
#' @param path Lokasi file csv
#'
#' @return data.frame
#'
#' @export

read_transaksi <- function(path){

  readr::read_csv(path)

}

#' Membaca Data Pengguna
#'
#' @param path lokasi file csv
#'
#' @return data.frame
#'
#' @export

read_pengguna <- function(path){

  readr::read_csv(path)

}

#' Membaca Data Stasiun
#'
#' @param path lokasi file
#'
#' @return data.frame
#'
#' @export

read_stasiun <- function(path){

  readr::read_csv(path)

}
