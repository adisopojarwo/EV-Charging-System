#' Ringkasan Operasional
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

ringkasan_operasional <- function(transaksi){

  data.frame(

    Total_Transaksi=nrow(transaksi),

    Total_Energi=sum(transaksi$energi_kwh),

    Total_Pendapatan=sum(transaksi$pendapatan),

    Rata_Durasi=mean(transaksi$durasi_menit)

  )

}

#' Top User
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

top_user <- function(transaksi){

  transaksi |>

    dplyr::group_by(user_id) |>

    dplyr::summarise(

      Jumlah_Transaksi=dplyr::n(),

      Total_Energi=sum(energi_kwh),

      Pendapatan=sum(pendapatan),

      .groups="drop"

    ) |>

    dplyr::arrange(

      dplyr::desc(Total_Energi)

    )

}

#' Laporan Bulanan
#'
#' @param transaksi Data transaksi
#'
#' @return data.frame
#'
#' @export

laporan_bulanan <- function(transaksi){

  transaksi |>

    dplyr::mutate(

      Bulan=format(tanggal,"%Y-%m")

    ) |>

    dplyr::group_by(Bulan) |>

    dplyr::summarise(

      Total_Transaksi=dplyr::n(),

      Total_Energi=sum(energi_kwh),

      Pendapatan=sum(pendapatan),

      .groups="drop"

    )

}

