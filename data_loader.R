# =========================================================================================
# DATA LOADER & PROCESSING FOR ACEH LANDWATCH DASHBOARD
# =========================================================================================

library(shiny)
library(bslib)
library(leaflet)
library(dplyr)
library(sf)
library(plotly)
library(readxl)
library(stringr)
library(tidyr)
library(scales)
library(htmltools)

# Disable S2 geometry engine to handle minor vertex issues in boundary coordinates
sf::sf_use_s2(FALSE)

utils::globalVariables(c(
  "Tahun", "Kehilangan_Hutan", "Total_Bencana", "Kota",
  "Luas_Ha", "Komoditas_Indo", "Status",
  "Warna_Status", "ADM2_EN", "Jenis_Bencana",
  "Persen_Hutan", "Luas_Hutan_Total", "Produktivitas", "Produksi",
  "Total_Desa_Terdampak", "Kejadian_Bencana", "Desa_Terdampak",
  "Luas_Panen", "Kota_Map", "Kommoditas", "Luas_Sawit", "Skor_Rawan"
))

# ==============================================================================
# FUNGSI BANTU
# ==============================================================================
bersihkan_angka <- function(x) {
  txt <- str_squish(as.character(x))
  txt <- str_replace_all(txt, ",", ".")
  txt <- ifelse(txt == "-" | txt == "", "0", txt)
  suppressWarnings(as.numeric(txt))
}

fmt_num <- function(x, digit = 0) {
  ifelse(is.na(x), "-", comma(round(x, digit)))
}

buat_top3_cards <- function(df, nama_kolom_nilai, icon_name = "medal", suffix = "") {
  if (nrow(df) == 0) {
    return(div(class = "empty-card", "Data tidak tersedia"))
  }

  items <- lapply(seq_len(min(3, nrow(df))), function(i) {
    row <- df[i, ]
    medal_class <- c("gold", "silver", "bronze")[i]

    div(
      class = paste("mini-rank-card", medal_class),
      div(class = "mini-rank-badge", paste0("#", i)),
      div(class = "mini-rank-icon", icon(icon_name, lib = "font-awesome")),
      div(
        class = "mini-rank-content",
        div(class = "mini-rank-title", as.character(row$Kota)),
        div(class = "mini-rank-value", paste0(fmt_num(row[[nama_kolom_nilai]], 2), suffix))
      )
    )
  })

  do.call(tagList, items)
}

# ==============================================================================
# PATH DATA
# ==============================================================================
excel_path <- "Data BPS Aceh 2021-2025.xlsx"
geojson_path <- "Peta/aceh_simplified.geojson"

# ==============================================================================
# BACA DATA
# ==============================================================================

# -------------------
# Var1 - Hutan
# -------------------
df_hutan <- read_excel(excel_path, sheet = "Var1") %>%
  rename(
    Kota = `Kabupaten/Kota`,
    Kehilangan_Hutan = `Kehilangan Tutupan Hutan (Ha)`,
    Persen_Hutan = `Persentase Tutupan Hutan (%)`,
    Luas_Hutan_Total = `Luas Tutupan Hutan (Ha)`
  ) %>%
  mutate(
    Kota = str_squish(Kota),
    Tahun = as.numeric(Tahun),
    Kehilangan_Hutan = bersihkan_angka(Kehilangan_Hutan),
    Persen_Hutan = bersihkan_angka(Persen_Hutan),
    Luas_Hutan_Total = bersihkan_angka(Luas_Hutan_Total)
  )

# -------------------
# Var3 - Padi
# -------------------
df_padi <- read_excel(excel_path, sheet = "Var3")
names(df_padi)[2] <- "Tahun"

df_padi <- df_padi %>%
  rename(
    Luas_Panen = `Luas Panen`,
    Produksi = `Produksi Padi`,
    Produktivitas = `Produktivitas`
  ) %>%
  mutate(
    Kota = str_squish(Kota),
    Tahun = as.numeric(Tahun),
    Produksi = bersihkan_angka(Produksi),
    Luas_Panen = bersihkan_angka(Luas_Panen),
    Produktivitas = bersihkan_angka(Produktivitas)
  )

# -------------------
# Var5 - Kejadian Bencana
# -------------------
df_bencana_kejadian_raw <- read_excel(excel_path, sheet = "Var5") %>%
  rename(
    Kota = `Kabupaten/Kota`,
    Kejadian_Bencana = `Jumlah Bencana`,
    Jenis_Bencana = `Jenis Bencana`
  ) %>%
  mutate(
    Kota = str_squish(Kota),
    Tahun = as.numeric(Tahun),
    Kejadian_Bencana = bersihkan_angka(Kejadian_Bencana),
    Jenis_Bencana = str_squish(Jenis_Bencana)
  ) %>%
  mutate(Kota = str_replace(Kota, "^Kota\\s+", "")) %>%
  filter(Kota != "Aceh")

# -------------------
# Var6 - Desa Terdampak
# -------------------
df_bencana_desa_raw <- read_excel(excel_path, sheet = "Var6") %>%
  rename(
    Kota = `Kabupaten/Kota`,
    Desa_Terdampak = `Jumlah Desa/Kelurahan yang Mengalami Bencana`,
    Jenis_Bencana = `Jenis Bencana`
  ) %>%
  mutate(
    Kota = str_squish(Kota),
    Tahun = as.numeric(Tahun),
    Desa_Terdampak = bersihkan_angka(Desa_Terdampak),
    Jenis_Bencana = str_squish(Jenis_Bencana)
  ) %>%
  mutate(Kota = str_replace(Kota, "^Kota\\s+", ""))

# -------------------
# Seleksi bencana relevan
# -------------------
jenis_bencana_relevan <- c(
  "Banjir",
  "Tanah Longsor",
  "Kebakaran Hutan dan Lahan",
  "Kebakaran Hutan",
  "Kebakaran Lahan"
)

df_bencana_kejadian <- df_bencana_kejadian_raw %>%
  filter(Jenis_Bencana %in% jenis_bencana_relevan)

df_bencana_desa <- df_bencana_desa_raw %>%
  filter(Jenis_Bencana %in% jenis_bencana_relevan)

# -------------------
# Var2 - Perkebunan provinsi
# -------------------
df_kebun <- read_excel(excel_path, sheet = "Var2")
names(df_kebun)[3] <- "Luas_Ha"

df_kebun <- df_kebun %>%
  mutate(
    Tahun = as.numeric(Tahun),
    Luas_Ha = bersihkan_angka(Luas_Ha)
  ) %>%
  mutate(Luas_Ha = replace_na(Luas_Ha, 0))

# -------------------
# Sawit kabupaten (opsional)
# -------------------
sheet_names <- excel_sheets(excel_path)
ada_sheet_sawit <- "SawitKabupaten" %in% sheet_names

if (ada_sheet_sawit) {
  df_sawit_kab <- read_excel(excel_path, sheet = "SawitKabupaten") %>%
    rename(
      Kota = `Kabupaten/Kota`,
      Luas_Sawit = `Luas Sawit`
    ) %>%
    mutate(
      Kota = str_squish(Kota),
      Tahun = as.numeric(Tahun),
      Luas_Sawit = bersihkan_angka(Luas_Sawit)
    ) %>%
    filter(!is.na(Tahun), !is.na(Luas_Sawit))
} else {
  df_sawit_kab <- tibble(
    Kota = character(),
    Tahun = numeric(),
    Luas_Sawit = numeric()
  )
}

# -------------------
# Agregasi bencana
# -------------------
df_bencana <- df_bencana_kejadian %>%
  group_by(Kota, Tahun) %>%
  summarise(Total_Bencana = sum(Kejadian_Bencana, na.rm = TRUE), .groups = "drop") %>%
  left_join(
    df_bencana_desa %>%
      group_by(Kota, Tahun) %>%
      summarise(Total_Desa_Terdampak = sum(Desa_Terdampak, na.rm = TRUE), .groups = "drop"),
    by = c("Kota", "Tahun")
  )

# -------------------
# Master table
# -------------------
df_gabung <- df_hutan %>%
  left_join(df_padi, by = c("Kota", "Tahun")) %>%
  left_join(df_bencana, by = c("Kota", "Tahun")) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# ==============================================================================
# PETA
# ==============================================================================
peta_sumatra <- st_read(geojson_path, quiet = TRUE)

peta_sumatra <- peta_sumatra %>%
  mutate(
    Kota_Map = str_replace_all(ADM2_EN, "Kabupaten |Kota ", ""),
    Kota_Map = str_squish(Kota_Map)
  )

peta_aceh <- peta_sumatra %>%
  filter(grepl("Aceh", ADM1_EN, ignore.case = TRUE)) %>%
  group_by(ADM2_EN) %>%
  summarise(geometry = st_union(geometry), .groups = "drop") %>%
  mutate(
    Kota_Map = str_replace_all(ADM2_EN, "Kabupaten |Kota ", ""),
    Kota_Map = str_squish(Kota_Map)
  ) %>%
  filter(Kota_Map %in% df_gabung$Kota)

# ==============================================================================
# THEME DASHBOARD
# ==============================================================================
tema_dashboard <- bs_theme(
  version = 5,
  bootswatch = "minty",
  primary = "#165b33",
  secondary = "#64748b",
  success = "#22c55e",
  info = "#0ea5e9",
  warning = "#f59e0b",
  danger = "#ef4444",
  bg = "#f8fff9",
  fg = "#0f172a",
  base_font = font_google("Inter", local = FALSE),
  heading_font = font_google("Poppins", local = FALSE)
)
