library(dplyr)
library(ggplot2)
library(readr)
library(forecast)
library(lubridate)
library(knitr)
library(scales)

pengguna <- read.csv("D:\\KULIAH SEM IV\\PRAKTIKUM KOMPUTASI STATISTIK\\EV-Charging-System\\data\\pengguna.csv",
                     sep = ",", header = T)
stasiun <- read.csv("D:\\KULIAH SEM IV\\PRAKTIKUM KOMPUTASI STATISTIK\\EV-Charging-System\\data\\stasiun.csv",
                    sep = ",", header = T)
charger <- read.csv("D:\\KULIAH SEM IV\\PRAKTIKUM KOMPUTASI STATISTIK\\EV-Charging-System\\data\\charger.csv",
                    sep = ",", header = T)
tarif <- read.csv("D:\\KULIAH SEM IV\\PRAKTIKUM KOMPUTASI STATISTIK\\EV-Charging-System\\data\\tarif.csv",
                  sep = ",", header = T)
transaksi <- read.csv("D:\\KULIAH SEM IV\\PRAKTIKUM KOMPUTASI STATISTIK\\EV-Charging-System\\data\\transaksi.csv",
                      sep = ",", header = T)

transaksi$tanggal <- as.Date(transaksi$tanggal)

ringkasan <- transaksi %>%
  summarise(
    Total_Transaksi = n(),
    Total_Energi = sum(energi_kwh),
    Total_Pendapatan = sum(pendapatan)
  )

ringkasan

kpi_stasiun <- transaksi %>%
  group_by(station_id) %>%
  summarise(
    Jumlah_Transaksi = n(),
    Total_Energi = sum(energi_kwh),
    Pendapatan = sum(pendapatan),
    Rata_Durasi = mean(durasi_menit)
  )

kpi_stasiun

utilisasi <- transaksi %>%
  group_by(charger_id) %>%
  summarise(
    Total_Transaksi = n(),
    Total_Energi = sum(energi_kwh)
  )

pendapatan_stasiun <- transaksi %>%
  group_by(station_id) %>%
  summarise(
    Pendapatan = sum(pendapatan)
  )

energi_bulanan <- transaksi %>%
  mutate(Bulan = floor_date(tanggal,"month")) %>%
  group_by(Bulan) %>%
  summarise(
    Energi = sum(energi_kwh)
  )

ts_energi <- ts(
  energi_bulanan$Energi,
  frequency = 12
)

model <- auto.arima(ts_energi)

prediksi <- forecast(model,h=1)

prediksi

ggplot(kpi_stasiun,
       aes(station_id,
           Total_Energi))+
  geom_col(fill="steelblue")+
  theme_minimal()

ggplot(pendapatan_stasiun,
       aes(station_id, Pendapatan)) +
  geom_col(fill = "darkgreen") +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-6,
      suffix = " Juta"
    )
  ) +
  labs(
    title = "Pendapatan per Stasiun",
    x = "Stasiun",
    y = "Pendapatan (Juta Rupiah)"
  ) +
  theme_minimal()

autoplot(prediksi)

names(pengguna)
names(stasiun)
names(charger)
names(tarif)
names(transaksi)

