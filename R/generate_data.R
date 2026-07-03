# ==========================================================
# GENERATE DATA
# PT GREEN CHARGE INDONESIA
# ==========================================================

# ==========================================================
# 1. PERSIAPAN
# ==========================================================

library(dplyr)
library(lubridate)

set.seed(123)

# ==========================================================
# 2. PARAMETER SIMULASI
# ==========================================================

n_user <- 100
n_station <- 5
charger_per_station <- 4
n_transaction <- 5000

# ==========================================================
# 3. DATA PENGGUNA
# ==========================================================

pengguna <- data.frame(
  user_id = sprintf("USR%03d", 1:n_user),
  
  nama = paste("User", 1:n_user),
  
  jenis_ev = sample(
    c("Mobil Listrik",
      "Motor Listrik"),
    n_user,
    replace = TRUE,
    prob = c(0.7,0.3)
  ),
  
  kota = sample(
    c("Jakarta",
      "Bandung",
      "Yogyakarta",
      "Semarang",
      "Surabaya"),
    n_user,
    replace = TRUE
  ),
  
  tanggal_daftar = sample(
    seq(
      as.Date("2025-01-01"),
      as.Date("2025-12-31"),
      by = "day"
    ),
    n_user,
    replace = TRUE
  )
)

# ==========================================================
# 4. DATA STASIUN
# ==========================================================

stasiun <- data.frame(
  
  station_id = sprintf("ST%02d",1:n_station),
  
  nama_stasiun = c(
    "Area Sudirman",
    "Area Thamrin",
    "Area Dago",
    "Area Malioboro",
    "Area Tunjungan"
  ),
  
  kota = c(
    "Jakarta",
    "Jakarta",
    "Bandung",
    "Yogyakarta",
    "Surabaya"
  ),
  
  jumlah_charger = charger_per_station
  
)

# ==========================================================
# 5. DATA CHARGER
# ==========================================================

charger <- expand.grid(
  
  station_id = stasiun$station_id,
  
  nomor = 1:charger_per_station
  
) %>%
  
  mutate(
    
    charger_id = sprintf("CH%03d",1:n()),
    
    tipe = sample(
      c("AC","DC Fast"),
      n(),
      replace = TRUE,
      prob = c(0.6,0.4)
    ),
    
    status = sample(
      c("Aktif","Maintenance"),
      n(),
      replace = TRUE,
      prob = c(0.9,0.1)
    )
    
  ) %>%
  
  select(
    charger_id,
    station_id,
    tipe,
    status
  )

# ==========================================================
# 6. DATA TARIF
# ==========================================================

tarif <- data.frame(
  
  tipe = c(
    "AC",
    "DC Fast"
  ),
  
  tarif_per_kwh = c(
    2500,
    3500
  )
  
)

# ==========================================================
# 7. DATA TRANSAKSI
# ==========================================================

transaksi <- data.frame(
  
  transaksi_id = sprintf("TRX%05d",1:n_transaction),
  
  tanggal = sample(
    seq(
      as.Date("2025-01-01"),
      as.Date("2025-12-31"),
      by="day"
    ),
    n_transaction,
    replace = TRUE
  ),
  
  user_id = sample(
    pengguna$user_id,
    n_transaction,
    replace = TRUE
  ),
  
  station_id = sample(
    stasiun$station_id,
    n_transaction,
    replace = TRUE
  ),
  
  durasi_menit = pmax(
    round(
      rnorm(
        n_transaction,
        mean = 55,
        sd = 20
      )
    ),
    15
  ),
  
  energi_kwh = round(
    pmax(
      rnorm(
        n_transaction,
        mean = 28,
        sd = 8
      ),
      5
    ),
    2
  ),
  
  metode_pembayaran = sample(
    c(
      "QRIS",
      "E-Wallet",
      "Kartu Kredit"
    ),
    n_transaction,
    replace = TRUE
  ),
  
  status_transaksi = sample(
    c(
      "Selesai",
      "Gagal",
      "Dibatalkan"
    ),
    n_transaction,
    replace = TRUE,
    prob = c(
      0.93,
      0.04,
      0.03
    )
  )
  
)

# ==========================================================
# 8. MENENTUKAN CHARGER SESUAI STASIUN
# ==========================================================

transaksi$charger_id <- sapply(
  
  transaksi$station_id,
  
  function(x){
    
    sample(
      
      charger$charger_id[
        charger$station_id == x
      ],
      
      1
      
    )
    
  }
  
)

# ==========================================================
# 9. MENENTUKAN JAM MULAI DAN JAM SELESAI
# ==========================================================

jam_mulai <- sample(
  
  seq.POSIXt(
    
    as.POSIXct("2025-01-01 00:00"),
    
    as.POSIXct("2025-01-01 23:45"),
    
    by = "15 min"
    
  ),
  
  n_transaction,
  
  replace = TRUE
  
)

transaksi$jam_mulai <- format(
  
  jam_mulai,
  
  "%H:%M"
  
)

transaksi$jam_selesai <- format(
  
  jam_mulai +
    
    transaksi$durasi_menit*60,
  
  "%H:%M"
  
)

# ==========================================================
# 10. MENAMBAHKAN TIPE CHARGER
# ==========================================================

transaksi <- transaksi %>%
  
  left_join(
    
    charger %>%
      
      select(
        charger_id,
        tipe
      ),
    
    by = "charger_id"
    
  )

# ==========================================================
# 11. MENAMBAHKAN TARIF
# ==========================================================

transaksi <- transaksi %>%
  
  left_join(
    
    tarif,
    
    by = "tipe"
    
  )

# ==========================================================
# 12. MENGHITUNG PENDAPATAN
# ==========================================================

transaksi <- transaksi %>%
  
  mutate(
    
    biaya_layanan = 2500,
    
    pendapatan =
      
      energi_kwh *
      
      tarif_per_kwh +
      
      biaya_layanan,
    
    bulan = format(
      
      tanggal,
      
      "%Y-%m"
      
    )
    
  )

# ==========================================================
# 13. SIMPAN DATA
# ==========================================================

write.csv(
  pengguna,
  "data/pengguna.csv",
  row.names = FALSE
)

write.csv(
  stasiun,
  "data/stasiun.csv",
  row.names = FALSE
)

write.csv(
  charger,
  "data/charger.csv",
  row.names = FALSE
)

write.csv(
  tarif,
  "data/tarif.csv",
  row.names = FALSE
)

write.csv(
  transaksi,
  "data/transaksi.csv",
  row.names = FALSE
)

# ==========================================================
# 14. INFORMASI
# ==========================================================

cat("\n=======================================\n")
cat("DATA BERHASIL DIBANGKITKAN\n")
cat("=======================================\n")

cat("Jumlah Pengguna   :", nrow(pengguna), "\n")
cat("Jumlah Stasiun    :", nrow(stasiun), "\n")
cat("Jumlah Charger    :", nrow(charger), "\n")
cat("Jumlah Transaksi  :", nrow(transaksi), "\n")

cat("=======================================\n")

cat("\nStruktur Dataset Transaksi\n")
print(names(transaksi))

