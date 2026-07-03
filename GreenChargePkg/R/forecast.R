#' Forecast Kebutuhan Energi
#'
#' Melakukan prediksi kebutuhan energi menggunakan model ARIMA.
#'
#' @param transaksi Data transaksi EV Charging
#' @param h Banyak periode yang diprediksi
#'
#' @return Objek forecast
#'
#' @import forecast
#' @importFrom stats ts
#' @import dplyr
#' @import lubridate
#'
#' @export

forecast_energi <- function(transaksi, h = 1){

  energi_bulanan <- transaksi |>

    dplyr::mutate(
      Bulan = lubridate::floor_date(tanggal, "month")
    ) |>

    dplyr::group_by(Bulan) |>

    dplyr::summarise(
      Energi = sum(energi_kwh),
      .groups = "drop"
    )

  ts_energi <- ts(
    energi_bulanan$Energi,
    frequency = 12
  )

  model <- forecast::auto.arima(ts_energi)

  hasil <- forecast::forecast(
    model,
    h = h
  )

  return(hasil)

}

#' Plot Forecast Energi
#'
#' Menampilkan grafik hasil prediksi energi.
#'
#' @param hasil Objek forecast
#'
#' @return Grafik
#'
#' @export

plot_forecast <- function(hasil){

  forecast::autoplot(hasil)

}

#' Ringkasan Forecast
#'
#' Menghasilkan tabel prediksi energi.
#'
#' @param hasil Objek forecast
#'
#' @return data.frame
#'
#' @export

ringkasan_forecast <- function(hasil){

  data.frame(

    Periode = seq_along(hasil$mean),

    Forecast = round(as.numeric(hasil$mean),2),

    Lower80 = round(as.numeric(hasil$lower[,1]),2),

    Upper80 = round(as.numeric(hasil$upper[,1]),2)

  )

}

