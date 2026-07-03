#' Monitoring Total Energi
#'
#' Menghitung total energi yang digunakan pada seluruh transaksi.
#'
#' @param transaksi Data transaksi
#'
#' @return Numeric
#'
#' @export

monitor_energi <- function(transaksi){

  sum(transaksi$energi_kwh)

}

#' Monitoring Pendapatan
#'
#' Menghitung total pendapatan dari seluruh transaksi.
#'
#' @param transaksi Data transaksi
#'
#' @return Numeric
#'
#' @export

monitor_pendapatan <- function(transaksi){

  sum(transaksi$pendapatan)

}

#' KPI Setiap Stasiun
#'
#' Menghasilkan KPI operasional tiap stasiun.
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

kpi_stasiun <- function(transaksi){

  transaksi |>

    dplyr::group_by(station_id) |>

    dplyr::summarise(

      Jumlah_Transaksi = dplyr::n(),

      Total_Energi = sum(energi_kwh),

      Pendapatan = sum(pendapatan),

      Rata_Durasi = mean(durasi_menit),

      .groups="drop"

    )

}

#' Utilisasi Charger
#'
#' Menghitung tingkat penggunaan charger.
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

cek_utilisasi <- function(transaksi){

  transaksi |>

    dplyr::group_by(charger_id) |>

    dplyr::summarise(

      Jumlah_Transaksi = dplyr::n(),

      Total_Energi = sum(energi_kwh),

      .groups="drop"

    )

}

#' Ringkasan Harian
#'
#' Menampilkan ringkasan transaksi setiap hari.
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

ringkasan_harian <- function(transaksi){

  transaksi |>

    dplyr::group_by(tanggal) |>

    dplyr::summarise(

      Total_Transaksi = dplyr::n(),

      Total_Energi = sum(energi_kwh),

      Pendapatan = sum(pendapatan),

      .groups="drop"

    )

}

#' Top Stasiun
#'
#' Menampilkan stasiun dengan energi terbesar.
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

top_stasiun <- function(transaksi){

  transaksi |>

    dplyr::group_by(station_id) |>

    dplyr::summarise(

      Energi = sum(energi_kwh),

      .groups="drop"

    ) |>

    dplyr::arrange(

      dplyr::desc(Energi)

    )

}

