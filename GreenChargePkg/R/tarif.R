#' Menampilkan Tarif Pengisian
#'
#' @param tarif Data tarif
#'
#' @return data.frame
#'
#' @export

lihat_tarif <- function(tarif){

  tarif

}

#' Mengubah Tarif Charger
#'
#' @param tarif Data tarif
#' @param tipe Jenis charger ("AC" atau "DC Fast")
#' @param tarif_baru Tarif baru per kWh
#'
#' @return data.frame
#'
#' @export

ubah_tarif <- function(tarif,
                       tipe,
                       tarif_baru){

  tarif$tarif_per_kwh[
    tarif$tipe == tipe
  ] <- tarif_baru

  tarif

}

#' Menghitung Total Biaya Charging
#'
#' @param energi Energi (kWh)
#' @param tarif Tarif per kWh
#' @param biaya_layanan Biaya layanan
#'
#' @return Numeric
#'
#' @export

hitung_biaya <- function(
    energi,
    tarif,
    biaya_layanan=2500
){

  energi*tarif + biaya_layanan

}

