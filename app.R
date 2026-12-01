## app.R ##

##install.packages("yaml", type = "binary")
library(yaml)
library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

# ============================================================
# 1. DATA  (dibaca langsung dari dua file Excel asli)
# ============================================================
find_xlsx <- function(pat) {
  f <- list.files(c(".", "data"), pattern = pat, full.names = TRUE, ignore.case = TRUE)
  f <- f[!grepl("^~\\$", basename(f))]
  if (length(f) == 0) stop("File Excel tidak ditemukan (pola: ", pat, "). Taruh di folder yang sama dengan app.R.")
  f[1]
}
XL_T <- find_xlsx("(41467|MOESM4).*\\.xlsx$")
XL_W <- find_xlsx("What_a_Waste.*\\.xlsx$")

rx  <- function(file, sheet) as.data.frame(readxl::read_excel(file, sheet = sheet, col_names = FALSE,
                                                              col_types = "text", .name_repair = "minimal"),
                                           stringsAsFactors = FALSE)
num <- function(x) suppressWarnings(as.numeric(x))

# ---- Sampah: What a Waste 3.0 (baris 1-2 header, data mulai baris 3) ----
raw_w <- rx(XL_W, "Country dataset")
raw_w <- raw_w[-(1:2), , drop = FALSE]
wcols <- c(iso3 = 1, region = 2, country = 3, income_group = 5, gdp = 6, population_2022 = 13,
           msw_t_y = 9, msw_kg_cap_day = 11, msw_2022_t_y = 12, msw_2030_t_y = 15, msw_2040_t_y = 18,
           msw_2050_t_y = 21, msw_2022_kg_cap_day = 14, msw_2030_kg_cap_day = 17, msw_2040_kg_cap_day = 20,
           msw_2050_kg_cap_day = 23, comp_food = 24, comp_glass = 25, comp_metal = 26, comp_paper = 27,
           comp_plastic = 28, comp_textile = 32, comp_other = 36, collect_total_pop = 51,
           collect_total_waste = 52, treat_open_dump = 56, treat_controlled_landfill = 57,
           treat_sanitary_landfill = 58, treat_unspecified_landfill = 59, treat_compost = 61,
           treat_recycling = 62, treat_incineration = 63, treat_uncollected = 67, unc_open_burned = 70,
           ewaste_t_y = 40, epr_present = 96, epr_mandatory = 104)
WASTE <- raw_w[, wcols, drop = FALSE]; names(WASTE) <- names(wcols)
txt_cols <- c("iso3", "region", "country", "income_group", "epr_present", "epr_mandatory")
for (cn in setdiff(names(WASTE), txt_cols)) WASTE[[cn]] <- num(WASTE[[cn]])
WASTE$country <- trimws(WASTE$country)
WASTE <- WASTE[!is.na(WASTE$iso3), ]
for (cn in grep("^(comp_|collect_|treat_|unc_)", names(WASTE), value = TRUE))
  if (max(WASTE[[cn]], na.rm = TRUE) <= 1.5) WASTE[[cn]] <- round(WASTE[[cn]] * 100, 3)

# ---- Karbon wisata: Nature Communications (Source Data) ----
d0  <- rx(XL_T, "Decomposition result")
hdr <- which(d0[[1]] == "kt")[1]
DEC <- d0[(hdr + 1):nrow(d0), 1:8]
names(DEC) <- c("country", "iso3", "technology", "supply_chain", "expenditure", "population",
                "private_vehicles", "total_kt")
DEC <- DEC[!is.na(DEC$iso3), ]
for (cn in names(DEC)[3:8]) DEC[[cn]] <- num(DEC[[cn]])

name2iso <- c(setNames(DEC$iso3, DEC$country),
              Russia = "RUS", `South Korea` = "KOR", Turkiye = "TUR", `United States of America` = "USA",
              Bahamas = "BHS", Congo = "COG", `Cote d'Ivoire` = "CIV", Czechia = "CZE", `DR Congo` = "COD",
              Egypt = "EGY", Gambia = "GMB", Iran = "IRN", Kyrgyzstan = "KGZ", Laos = "LAO",
              Slovakia = "SVK", Syria = "SYR", Venezuela = "VEN", Vietnam = "VNM", Yemen = "YEM")
name2iso <- c(name2iso, setNames(WASTE$iso3, WASTE$country))
to_iso <- function(n) unname(name2iso[n])

f1 <- rx(XL_T, "Figure 1")
i_rba <- which(f1[[1]] == "RBA")[1]; i_dba <- which(f1[[1]] == "DBA")[1]
RBA <- f1[(i_rba + 1):(i_dba - 1), 1:5]; names(RBA) <- c("country", "domestic_mt", "outbound_mt", "total_mt", "share_pct")
DBA <- f1[(i_dba + 1):nrow(f1), 1:5];     names(DBA) <- c("country", "domestic_mt", "inbound_mt", "total_mt", "share_pct")
for (tb in c("RBA", "DBA")) {
  x <- get(tb); x <- x[!is.na(x$country), ]
  for (cn in names(x)[2:5]) x[[cn]] <- num(x[[cn]])
  x$iso3 <- to_iso(x$country); assign(tb, x)
}

f2 <- rx(XL_T, "Figure 2")
val2 <- function(k) num(f2[[2]][which(f2[[1]] == k)[1]])
F09 <- val2("2009"); F19 <- val2("2019"); FDIFF <- val2("Difference")
drv <- c("Technology", "Supply chain", "Expenditure", "Population", "Private vehicles")
GD  <- setNames(vapply(drv, val2, numeric(1)), drv)
GDEC <- data.frame(driver = drv, mt = unname(GD))
GFP  <- data.frame(item = c("2009", "2019", "Difference"), value_mt = c(F09, F19, FDIFF))

f4 <- rx(XL_T, "Figure 4")
h4 <- which(f4[[1]] == "Country")[1]
PC <- f4[(h4 + 1):nrow(f4), 1:4]; names(PC) <- c("country", "log10_gdp_cap", "cf_tcap", "cf_tcap_adj")
PC <- PC[!is.na(PC$country), ]
for (cn in names(PC)[2:4]) PC[[cn]] <- num(PC[[cn]])
PC$iso3 <- to_iso(PC$country); PC <- PC[!is.na(PC$iso3), ]

# ---- Gabungan per negara (ISO3) ----
W <- WASTE
W <- merge(W, setNames(DEC[, c("iso3", "technology", "supply_chain", "expenditure", "population", "private_vehicles", "total_kt")],
                       c("iso3", "technology", "supply_chain", "expenditure", "drv_population", "private_vehicles", "tourism_delta_kt")),
           by = "iso3", all.x = TRUE, sort = FALSE)
W <- merge(W, PC[, c("iso3", "log10_gdp_cap", "cf_tcap", "cf_tcap_adj")], by = "iso3", all.x = TRUE, sort = FALSE)
W <- merge(W, setNames(RBA[, c("iso3", "total_mt")], c("iso3", "tourism_rba_mt")), by = "iso3", all.x = TRUE, sort = FALSE)
W$gdp_per_cap <- W$gdp / W$population_2022
PC <- merge(PC, W[, c("iso3", "region")], by = "iso3", all.x = TRUE)

DEC2 <- DEC[!grepl("^X", DEC$iso3) & DEC$iso3 != "DYE", ]

REGIONS <- sort(unique(W$region))

PAL <- list(magenta = "#e76f51", purple = "#6a4c93", violet = "#1d7874",
            cyan = "#2a9d8f", blue = "#4fa3c7", pink = "#e9c46a")
REGCOL <- setNames(c("#2a9d8f", "#e76f51", "#e9c46a", "#4fa3c7", "#1d7874", "#f4a261", "#8ab17d"), REGIONS)

COMP_COLS  <- c("comp_food", "comp_paper", "comp_plastic", "comp_glass", "comp_metal", "comp_textile", "comp_other")
COMP_KEYS  <- c("c_food", "c_paper", "c_plastic", "c_glass", "c_metal", "c_textile", "c_other")
TREAT_COLS <- c("treat_open_dump", "treat_controlled_landfill", "treat_sanitary_landfill",
                "treat_unspecified_landfill", "treat_compost", "treat_recycling",
                "treat_incineration", "treat_uncollected")
TREAT_KEYS <- c("t_open", "t_ctrl", "t_san", "t_unsp", "t_comp", "t_recy", "t_inc", "t_unc")

REGV <- c(msw_kg_cap_day = "v_msw_cap", msw_t_y = "v_msw_t", gdp_per_cap = "v_gdpcap",
          population_2022 = "v_pop", comp_food = "v_food", comp_plastic = "v_plastic",
          comp_paper = "v_paper", treat_recycling = "v_recycle", treat_open_dump = "v_dump",
          collect_total_waste = "v_collect", cf_tcap = "v_cf", cf_tcap_adj = "v_cfadj",
          tourism_rba_mt = "v_rba", tourism_delta_kt = "v_delta", expenditure = "v_exp",
          private_vehicles = "v_veh")

# ============================================================
# 2. KAMUS BAHASA  (id = Indonesia, en = English)
# ============================================================
TX <- list(
  brand    = c(id = "NATURIX", en = "NATURIX"),
  title    = c(id = "Analisis Hubungan Aktivitas Pariwisata Internasional dengan Timbulan Sampah dan Emisi CO\u2082 Penerbangan: Studi Komparatif di Berbagai Negara",
               en = "Analysis of the Relationship between International Tourism Activity, Waste Generation and Aviation CO\u2082 Emissions: A Comparative Study across Countries"),
  subtitle = c(id = "Sumber data: Drivers of global tourism carbon emissions (Nature Communications, 2024) dan World Bank What a Waste 3.0 (2026)",
               en = "Data: Drivers of global tourism carbon emissions (Nature Communications, 2024) and World Bank What a Waste 3.0 (2026)"),
  m_dash = c(id = "Dashboard", en = "Dashboard"),
  m_carbon = c(id = "Emisi Karbon Wisata", en = "Tourism Carbon"),
  m_waste = c(id = "Timbulan Sampah", en = "Waste Generation"),
  m_drivers = c(id = "Pendorong Emisi", en = "Emission Drivers"),
  m_heat = c(id = "Heat Map", en = "Heat Map"),
  m_reg = c(id = "Regresi", en = "Regression"),
  m_biz = c(id = "Peluang Bisnis", en = "Business Opportunities"),
  m_data = c(id = "Data & Unduh", en = "Data & Download"),
  m_about = c(id = "Tentang", en = "About"),
  filters = c(id = "FILTER", en = "FILTERS"),
  region = c(id = "Wilayah", en = "Region"),
  country = c(id = "Negara (detail)", en = "Country (detail)"),
  all_regions = c(id = "Semua wilayah", en = "All regions"),
  k_carbon = c(id = "Emisi karbon wisata global 2019", en = "Global tourism carbon 2019"),
  k_delta = c(id = "Kenaikan 2009-2019", en = "Increase 2009-2019"),
  k_msw = c(id = "Total sampah (MSW)", en = "Total waste (MSW)"),
  k_cap = c(id = "Rata-rata per kapita/hari", en = "Average per capita/day"),
  yr = c(id = "tahun", en = "year"),
  g_recycle = c(id = "Daur ulang (median)", en = "Recycling (median)"),
  g_collect = c(id = "Cakupan pengumpulan", en = "Collection coverage"),
  g_epr = c(id = "Negara dengan EPR", en = "Countries with EPR"),
  comp_title = c(id = "Komposisi Sampah (rata-rata)", en = "Waste Composition (average)"),
  dot_note = c(id = "1 titik = 5% berat sampah", en = "1 dot = 5% of waste weight"),
  proj_title = c(id = "Proyeksi Timbulan Sampah 2022-2050", en = "Waste Generation Projection 2022-2050"),
  proj_t = c(id = "Ton/tahun", en = "Tonnes/year"),
  proj_kg = c(id = "kg/kapita/hari", en = "kg/capita/day"),
  radar_title = c(id = "Pendorong Emisi Wisata 2009-2019 (kt)", en = "Tourism Emission Drivers 2009-2019 (kt)"),
  no_drv = c(id = "Data dekomposisi tidak tersedia untuk negara ini", en = "No decomposition data for this country"),
  treat_title = c(id = "Pengolahan Sampah", en = "Waste Treatment"),
  treat_fb = c(id = "(rata-rata wilayah)", en = "(regional average)"),
  top_title = c(id = "Negara dengan Emisi Wisata Terbesar (Mt CO2)", en = "Top Tourism Carbon Countries (Mt CO2)"),
  domestic = c(id = "Domestik", en = "Domestic"),
  outbound = c(id = "Perjalanan keluar", en = "Outbound"),
  inbound = c(id = "Perjalanan masuk", en = "Inbound"),
  acc = c(id = "Metode akuntansi", en = "Accounting"),
  rba = c(id = "RBA (asal wisatawan)", en = "RBA (residence)"),
  dba = c(id = "DBA (tujuan wisata)", en = "DBA (destination)"),
  scatter_title = c(id = "Pendapatan vs Emisi Wisata per Kapita", en = "Income vs Tourism Emission per Capita"),
  x_gdp = c(id = "log10 PDB per kapita", en = "log10 GDP per capita"),
  y_cf = c(id = "Emisi (t/kapita)", en = "Emission (t/capita)"),
  metric = c(id = "Ukuran", en = "Metric"),
  wf_title = c(id = "Dekomposisi Emisi Wisata Global 2009 -> 2019 (Mt)", en = "Global Tourism Emission Decomposition 2009 -> 2019 (Mt)"),
  topdrv_title = c(id = "Perubahan Emisi per Negara & Pendorong (kt)", en = "Emission Change by Country & Driver (kt)"),
  d_tech = c(id = "Teknologi", en = "Technology"),
  d_supply = c(id = "Rantai pasok", en = "Supply chain"),
  d_exp = c(id = "Pengeluaran", en = "Expenditure"),
  d_pop = c(id = "Populasi", en = "Population"),
  d_veh = c(id = "Kendaraan pribadi", en = "Private vehicles"),
  c_food = c(id = "Makanan/organik", en = "Food/organic"),
  c_paper = c(id = "Kertas", en = "Paper"),
  c_plastic = c(id = "Plastik", en = "Plastic"),
  c_glass = c(id = "Kaca", en = "Glass"),
  c_metal = c(id = "Logam", en = "Metal"),
  c_textile = c(id = "Tekstil", en = "Textile"),
  c_other = c(id = "Lainnya", en = "Other"),
  t_open = c(id = "Open dump", en = "Open dump"),
  t_ctrl = c(id = "Landfill terkendali", en = "Controlled landfill"),
  t_san = c(id = "Sanitary landfill", en = "Sanitary landfill"),
  t_unsp = c(id = "Landfill (tak spesifik)", en = "Landfill (unspecified)"),
  t_comp = c(id = "Kompos", en = "Compost"),
  t_recy = c(id = "Daur ulang", en = "Recycling"),
  t_inc = c(id = "Insinerasi", en = "Incineration"),
  t_unc = c(id = "Tidak terkumpul", en = "Uncollected"),
  w_rank = c(id = "15 Negara dengan Sampah per Kapita Tertinggi (kg/kapita/hari)", en = "Top 15 Countries by Waste per Capita (kg/capita/day)"),
  w_comp = c(id = "Komposisi Sampah per Wilayah (%)", en = "Waste Composition by Region (%)"),
  w_treat = c(id = "Pengolahan Sampah per Kelompok Pendapatan (%)", en = "Waste Treatment by Income Group (%)"),
  w_proj = c(id = "Proyeksi Total Sampah per Wilayah (juta ton)", en = "Projected Total Waste by Region (million tonnes)"),
  w_top20 = c(id = "20 Negara Penghasil Sampah Terbesar: Komposisi (%)", en = "Top 20 Waste-Generating Countries: Composition (%)"),
  heat_comp = c(id = "Heat Map Komposisi Sampah x Wilayah (%)", en = "Waste Composition x Region Heat Map (%)"),
  heat_treat = c(id = "Heat Map Pengolahan Sampah x Wilayah (%)", en = "Waste Treatment x Region Heat Map (%)"),
  heat_corr = c(id = "Heat Map Korelasi Variabel Kunci", en = "Key Variable Correlation Heat Map"),
  reg_y = c(id = "Variabel terikat (Y)", en = "Dependent variable (Y)"),
  reg_x = c(id = "Variabel bebas (X)", en = "Independent variable(s) (X)"),
  reg_log = c(id = "Transformasi log natural (untuk variabel bernilai > 0)", en = "Natural-log transform (for variables > 0)"),
  reg_stats = c(id = "Ringkasan Model", en = "Model Summary"),
  reg_coef = c(id = "Koefisien Regresi", en = "Regression Coefficients"),
  reg_plot = c(id = "Plot Regresi", en = "Regression Plot"),
  reg_resid = c(id = "Plot Residual", en = "Residual Plot"),
  reg_interp = c(id = "Interpretasi Otomatis", en = "Automatic Interpretation"),
  reg_need = c(id = "Pilih Y dan minimal satu X yang berbeda.", en = "Pick Y and at least one different X."),
  reg_n = c(id = "Data lengkap terlalu sedikit untuk model ini. Kurangi variabel X atau ganti filter wilayah.", en = "Too few complete observations. Reduce X variables or change the region filter."),
  reg_dl = c(id = "Unduh koefisien (CSV)", en = "Download coefficients (CSV)"),
  reg_note = c(id = "Catatan: regresi lintas negara menunjukkan hubungan (asosiasi), bukan sebab-akibat.", en = "Note: cross-country regression shows association, not causation."),
  v_msw_cap = c(id = "Sampah per kapita (kg/hari)", en = "Waste per capita (kg/day)"),
  v_msw_t = c(id = "Total sampah (ton/tahun)", en = "Total waste (t/year)"),
  v_gdpcap = c(id = "PDB per kapita (USD)", en = "GDP per capita (USD)"),
  v_pop = c(id = "Populasi 2022", en = "Population 2022"),
  v_food = c(id = "Sampah makanan (%)", en = "Food waste (%)"),
  v_plastic = c(id = "Sampah plastik (%)", en = "Plastic waste (%)"),
  v_paper = c(id = "Sampah kertas (%)", en = "Paper waste (%)"),
  v_recycle = c(id = "Daur ulang (%)", en = "Recycling (%)"),
  v_dump = c(id = "Open dump (%)", en = "Open dump (%)"),
  v_collect = c(id = "Cakupan pengumpulan (% sampah)", en = "Collection coverage (% waste)"),
  v_cf = c(id = "Emisi wisata keluar (t/kapita)", en = "Outbound tourism emission (t/cap)"),
  v_cfadj = c(id = "Emisi wisata (t/kapita, disesuaikan)", en = "Tourism emission (t/cap, adjusted)"),
  v_rba = c(id = "Emisi wisata RBA (Mt)", en = "Tourism emission RBA (Mt)"),
  v_delta = c(id = "Perubahan emisi wisata 2009-2019 (kt)", en = "Tourism emission change 2009-2019 (kt)"),
  v_exp = c(id = "Pendorong: pengeluaran (kt)", en = "Driver: expenditure (kt)"),
  v_veh = c(id = "Pendorong: kendaraan pribadi (kt)", en = "Driver: private vehicles (kt)"),
  r2 = c(id = "R kuadrat", en = "R-squared"),
  adjr2 = c(id = "R kuadrat adj.", en = "Adj. R-squared"),
  nobs = c(id = "Jumlah negara (n)", en = "Countries (n)"),
  pF = c(id = "p-value model (F)", en = "Model p-value (F)"),
  biz_assump = c(id = "Asumsi (dapat diubah)", en = "Assumptions (editable)"),
  biz_org = c(id = "Organik yang berhasil diolah (%)", en = "Organic waste captured (%)"),
  biz_plas = c(id = "Plastik yang berhasil didaur ulang (%)", en = "Plastic recovered (%)"),
  biz_pc = c(id = "Harga kompos (USD/ton)", en = "Compost price (USD/t)"),
  biz_pp = c(id = "Harga plastik daur ulang (USD/ton)", en = "Recycled plastic price (USD/t)"),
  biz_rank = c(id = "15 Negara dengan Indeks Peluang Tertinggi", en = "Top 15 Countries by Opportunity Index"),
  biz_table = c(id = "Tabel Peluang per Negara", en = "Opportunity Table by Country"),
  biz_sel = c(id = "Potensi negara terpilih", en = "Selected country potential"),
  biz_index = c(id = "Indeks peluang (0-100)", en = "Opportunity index (0-100)"),
  biz_dl = c(id = "Unduh tabel peluang (CSV)", en = "Download opportunity table (CSV)"),
  biz_formula = c(id = "Indeks = 35% tonase organik + 25% tonase plastik + 20% celah daur ulang + 20% intensitas emisi wisata (peringkat persentil; nilai kosong diisi median). Pendapatan = ton x tingkat tangkap x harga asumsi.",
                  en = "Index = 35% organic tonnage + 25% plastic tonnage + 20% recycling gap + 20% tourism emission intensity (percentile rank; blanks filled with median). Revenue = tonnes x capture rate x assumed price."),
  org_t = c(id = "Organik (ton/th)", en = "Organic (t/yr)"),
  pla_t = c(id = "Plastik (ton/th)", en = "Plastic (t/yr)"),
  rev_c = c(id = "Pendapatan kompos (juta USD)", en = "Compost revenue (M USD)"),
  rev_p = c(id = "Pendapatan plastik (juta USD)", en = "Plastic revenue (M USD)"),
  biz_two_t = c(id = "Tiga Peluang Bisnis Utama", en = "The Three Main Business Opportunities"),
  bz1_t = c(id = "Kompos & biogas dari sampah organik", en = "Compost & biogas from organic waste"),
  bz2_t = c(id = "Pusat daur ulang plastik & botol", en = "Plastic & bottle recycling hubs"),
  ds_pick = c(id = "Pilih dataset", en = "Choose dataset"),
  ds_merged = c(id = "Data gabungan (sampah + karbon wisata)", en = "Merged data (waste + tourism carbon)"),
  ds_waste = c(id = "Sampah per negara (What a Waste 3.0)", en = "Waste by country (What a Waste 3.0)"),
  ds_rba = c(id = "Karbon wisata RBA", en = "Tourism carbon RBA"),
  ds_dba = c(id = "Karbon wisata DBA", en = "Tourism carbon DBA"),
  ds_dec = c(id = "Dekomposisi pendorong per negara", en = "Driver decomposition by country"),
  ds_pc = c(id = "Emisi per kapita vs PDB", en = "Per-capita emission vs GDP"),
  dl_csv = c(id = "Unduh dataset terpilih (CSV)", en = "Download selected dataset (CSV)"),
  dl_xlsx = c(id = "Unduh semua dataset (Excel)", en = "Download all datasets (Excel)"),
  dl_filt = c(id = "Unduh data gabungan sesuai filter wilayah (CSV)", en = "Download merged data for current region filter (CSV)"),
  about_h = c(id = "Tentang dashboard", en = "About this dashboard"),
  about_1 = c(id = "Dashboard ini menghubungkan dua sisi dampak lingkungan pariwisata: emisi karbon perjalanan wisata dan timbulan sampah padat perkotaan (MSW).",
              en = "This dashboard links two environmental impacts of tourism: carbon emissions from travel and municipal solid waste (MSW) generation."),
  about_2 = c(id = "Penting: kedua dataset berskala NEGARA, bukan data satu kawasan wisata. Dashboard ini cocok untuk perbandingan antarnegara. Untuk kawasan wisata tertentu, tambahkan data lokal (kunjungan, sampah per destinasi) ke folder data/.",
              en = "Important: both datasets are COUNTRY-level, not single tourism sites. Use this for cross-country comparison. For a specific destination, add local data (visits, waste per destination) to the data/ folder."),
  about_3 = c(id = "Cara membaca: ubah filter wilayah dan negara di sidebar; semua grafik ikut berubah. Bahasa dan tema (gelap/terang) bisa diganti di pojok kanan atas.",
              en = "How to read: change the region and country filters in the sidebar; all charts update. Language and theme (dark/light) are switchable at the top right."),
  about_4 = c(id = "Sumber: Drivers of global tourism carbon emissions, Nature Communications (2024), Source Data; World Bank, What a Waste 3.0 Country Dataset (2026).",
              en = "Sources: Drivers of global tourism carbon emissions, Nature Communications (2024), Source Data; World Bank, What a Waste 3.0 Country Dataset (2026).")
)

# ---- Tim penyusun (semua berperan sama: Penyusun) ----
AUTHORS <- data.frame(
  name  = c("KAKA JAUZAA PRATAMA", "RASIA"),
  nim   = c("250907500026", "250907500028"),
  class = c("KELAS C", "KELAS C"),
  photo = c("kaka", "rasia"),
  stringsAsFactors = FALSE)

TX <- c(TX, list(
  auth_h = c(id = "Tim Penyusun", en = "Authors"),
  auth_lbl = c(id = "Penyusun", en = "Authors"),
  role = c(id = "Peran", en = "Role"),
  nim = c(id = "NIM", en = "Student ID"),
  cls = c(id = "Kelas", en = "Class"),
  name_l = c(id = "Nama", en = "Name"),
  ch_pick = c(id = "Pilih jenis grafik", en = "Choose chart type"),
  ch_scatter = c(id = "Scatter + garis regresi", en = "Scatter + regression line"),
  ch_bubble = c(id = "Bubble (ukuran = populasi, warna = wilayah)", en = "Bubble (size = population, colour = region)"),
  ch_avf = c(id = "Nilai aktual vs prediksi", en = "Actual vs fitted"),
  ch_resid = c(id = "Residual vs prediksi", en = "Residuals vs fitted"),
  ch_hist = c(id = "Histogram residual", en = "Residual histogram"),
  ch_qq = c(id = "Q-Q plot residual", en = "Residual Q-Q plot"),
  ch_coef = c(id = "Koefisien terstandar + interval 95%", en = "Standardised coefficients + 95% CI"),
  ch_cook = c(id = "Cook's distance (negara berpengaruh)", en = "Cook's distance (influential countries)"),
  pred_title = c(id = "Prediksi dari Model Regresi", en = "Prediction from the Regression Model"),
  pred_fit = c(id = "Prediksi Y", en = "Predicted Y"),
  pred_lwr = c(id = "Batas bawah 95%", en = "Lower 95%"),
  pred_upr = c(id = "Batas atas 95%", en = "Upper 95%"),
  pred_note = c(id = "Isi nilai X di atas (satuan asli). Interval 95% adalah interval prediksi untuk satu negara baru.",
                en = "Enter X values above (original units). The 95% band is a prediction interval for a single new country."),
  biz_intro_t = c(id = "Penjelasan Peluang Bisnis", en = "Business Opportunity Overview"),
  biz_intro_1 = c(id = "Halaman ini menunjukkan tiga peluang usaha dari data sampah wisata: (1) kompos dari sampah organik, (2) daur ulang plastik, dan (3) budidaya maggot BSF. Semakin besar sampah organik dan plastik suatu negara, semakin rendah daur ulangnya, dan semakin tinggi emisi wisatanya, semakin besar ruang usahanya. Skor itu dirangkum dalam Indeks Peluang 0-100.",
                  en = "This page shows three businesses from tourism waste data: (1) compost from organic waste, (2) plastic recycling, and (3) BSF maggot farming. The more organic and plastic waste a country has, the lower its recycling, and the higher its tourism emissions, the more room there is for business. These are summarised in an Opportunity Index from 0 to 100."),
  biz_intro_2 = c(id = "Cara membaca: atur asumsi di kiri, lihat peringkat negara, cek negara terpilih, lalu lihat perkiraan pendapatan 2022-2050.",
                  en = "How to read: set the assumptions on the left, see the country ranking, check the selected country, then view the 2022-2050 revenue projection."),
  biz_more = c(id = "Cara memulai & risiko", en = "How to start & risks"),
  biz_how = c(id = "Cara memulai:", en = "How to start:"),
  biz_risk = c(id = "Risiko:", en = "Risks:"),
  pred_biz_t = c(id = "Prediksi Potensi Pendapatan 2022-2050 (juta USD/tahun)", en = "Projected Revenue Potential 2022-2050 (M USD/year)"),
  biz_scope = c(id = "Cakupan", en = "Scope"),
  scope_c = c(id = "Negara terpilih", en = "Selected country"),
  scope_f = c(id = "Semua negara pada filter wilayah", en = "All countries in region filter"),
  scn_cons = c(id = "Konservatif (0,5x tingkat tangkap)", en = "Conservative (0.5x capture)"),
  scn_base = c(id = "Dasar (1x)", en = "Base (1x)"),
  scn_opt = c(id = "Optimis (1,5x)", en = "Optimistic (1.5x)"),
  rev_unit = c(id = "Juta USD/tahun", en = "M USD/year"),
  pred_biz_tbl = c(id = "Rincian Prediksi", en = "Projection Details"),
  about_5 = c(id = "Tentang prediksi: proyeksi sampah 2022-2050 berasal dari World Bank (What a Waste 3.0). Prediksi pendapatan adalah simulasi dari asumsi harga dan tingkat tangkap yang Anda atur. Skenario emisi hanyalah ekstrapolasi sederhana dari dua titik (2009 dan 2019), bukan model peramalan. Semuanya bersifat indikatif.",
              en = "About predictions: 2022-2050 waste projections come from the World Bank (What a Waste 3.0). Revenue predictions are simulations from the price and capture assumptions you set. Emission scenarios are simple extrapolations from two points (2009 and 2019), not a forecasting model. All are indicative.")
))

TX <- c(TX, list(
  # ---- Fitur baru ----
  m_compare   = c(id = "Bandingkan Negara", en = "Compare Countries"),
  m_scorecard = c(id = "Kartu Skor", en = "Scorecard"),
  m_simulator = c(id = "Simulator What-If", en = "What-If Simulator"),
  m_indonesia = c(id = "Indonesia dalam Fokus", en = "Indonesia in Focus"),
  m_glossary  = c(id = "Glosarium", en = "Glossary"),
  # ---- Maggot ----
  bz3_t       = c(id = "Budidaya Maggot BSF (Black Soldier Fly)", en = "BSF Maggot Farming (Black Soldier Fly)"),
  mag_what    = c(id = "Apa itu:", en = "What it is:"),
  mag_why     = c(id = "Mengapa masuk akal (data):", en = "Why it makes sense (data):"),
  mag_how     = c(id = "Cara memulai:", en = "How to start:"),
  mag_risk    = c(id = "Risiko:", en = "Risks:"),
  mag_calc_t  = c(id = "Kalkulator Maggot BSF", en = "BSF Maggot Calculator"),
  mag_mode    = c(id = "Mode kalkulator", en = "Calculator mode"),
  mag_unit    = c(id = "Unit usaha (input manual kg/hari)", en = "Business unit (manual kg/day input)"),
  mag_country = c(id = "Potensi kawasan/negara (dari data)", en = "Area/country potential (from data)"),
  mag_input   = c(id = "Sampah organik yang diterima (kg/hari)", en = "Organic waste received (kg/day)"),
  mag_red     = c(id = "Laju reduksi (% berat awal yang hilang)", en = "Reduction rate (% weight lost)"),
  mag_ratio_f = c(id = "Rasio maggot segar (% dari berat awal)", en = "Fresh larvae ratio (% of initial weight)"),
  mag_ratio_k = c(id = "Rasio kasgot/pupuk (% dari berat awal)", en = "Frass/fertiliser ratio (% of initial weight)"),
  mag_harga_f = c(id = "Harga maggot segar (Rp/kg)", en = "Fresh larvae price (IDR/kg)"),
  mag_harga_k = c(id = "Harga maggot kering (Rp/kg)", en = "Dried larvae price (IDR/kg)"),
  mag_harga_g = c(id = "Harga kasgot (Rp/kg)", en = "Frass price (IDR/kg)"),
  mag_kurs    = c(id = "Kurs (Rp per USD 1)", en = "Exchange rate (IDR per USD 1)"),
  mag_capex_t = c(id = "Modal Awal (Rp)", en = "Initial Investment (IDR)"),
  mag_opex_t  = c(id = "Biaya Operasional/bulan (Rp)", en = "Monthly Operating Cost (IDR)"),
  mag_capex   = c(id = "Rak + kandang + mesin + bibit (asumsi)", en = "Shelves + housing + equipment + seeds (assumed)"),
  mag_opex    = c(id = "Tenaga kerja + listrik + angkut (asumsi)", en = "Labour + electricity + transport (assumed)"),
  mag_capture = c(id = "% sampah organik yang tertangkap (dari data)", en = "% organic waste captured (from data)"),
  mag_res_f   = c(id = "Maggot segar/hari (kg)", en = "Fresh larvae/day (kg)"),
  mag_res_d   = c(id = "Maggot kering/hari (kg)", en = "Dried larvae/day (kg)"),
  mag_res_g   = c(id = "Kasgot/hari (kg)", en = "Frass/day (kg)"),
  mag_rev     = c(id = "Pendapatan/bulan (Rp)", en = "Revenue/month (IDR)"),
  mag_profit  = c(id = "Laba/bulan (Rp)", en = "Profit/month (IDR)"),
  mag_bep     = c(id = "BEP (bulan balik modal)", en = "Payback period (months)"),
  mag_roi     = c(id = "ROI tahunan (%)", en = "Annual ROI (%)"),
  mag_env     = c(id = "Dampak Lingkungan", en = "Environmental Impact"),
  mag_tbl_t   = c(id = "Perbandingan: Kompos vs Maggot vs Biogas", en = "Comparison: Compost vs Maggot vs Biogas"),
  mag_road    = c(id = "Peta Jalan BSF (Siklus 40-45 hari)", en = "BSF Roadmap (40-45 day cycle)"),
  mag_note    = c(id = "Harga dan rasio konversi bervariasi antar lokasi. Nilai default dari literatur dan pasar Indonesia 2024. Cocokkan dengan data lokal Anda sebelum investasi.", en = "Prices and conversion ratios vary by location. Default values from Indonesian literature and market 2024. Validate with local data before investing."),
  mag_sensitivity_t = c(id = "Sensitivitas Laba terhadap Harga (±20%)", en = "Profit Sensitivity to Price (±20%)"),
  # ---- Unified Calculator Translations ----
  biz_calc_title = c(id = "Kalkulator Kelayakan Bisnis Berkelanjutan", en = "Sustainable Business Feasibility Calculator"),
  biz_calc_type  = c(id = "Pilih Peluang Bisnis yang Ingin Dihitung:", en = "Select Business Opportunity to Calculate:"),
  opt_maggot     = c(id = "Budidaya Maggot BSF", en = "BSF Maggot Farming"),
  opt_compost    = c(id = "Kompos & Pupuk Organik", en = "Compost & Organic Fertiliser"),
  opt_plastic    = c(id = "Daur Ulang Plastik", en = "Plastic Recycling"),
  calc_btn_jump  = c(id = "Hitung di Kalkulator \u2193", en = "Calculate Below \u2193"),
  calc_active_badge = c(id = "\u2714 Sedang Dihitung", en = "\u2714 Currently Selected"),
  # ---- Kompos Calculator ----
  cmp_calc_t     = c(id = "Kalkulator Usaha Kompos & Pupuk Organik", en = "Compost & Organic Fertiliser Calculator"),
  cmp_input_l    = c(id = "Sampah organik masuk (kg/hari)", en = "Organic waste input (kg/day)"),
  cmp_cap_l      = c(id = "% sampah organik ditangkap (dari data)", en = "% organic waste captured (from data)"),
  cmp_yield_s_l  = c(id = "Rendemen kompos padat jadi (% sampah)", en = "Solid compost yield (% of waste)"),
  cmp_yield_l_l  = c(id = "Rendemen pupuk cair / POC (% sampah)", en = "Liquid fertiliser (POC) yield (%)"),
  cmp_price_s_l  = c(id = "Harga kompos padat (Rp/kg)", en = "Solid compost price (IDR/kg)"),
  cmp_price_l_l  = c(id = "Harga pupuk cair POC (Rp/liter)", en = "Liquid fertiliser price (IDR/litre)"),
  cmp_capex_l    = c(id = "Modal Awal (Rp) - Chopper + Bak Aerasi + Ayakan", en = "Initial Investment (IDR) - Chopper + Aeration + Sieve"),
  cmp_opex_l     = c(id = "Biaya Operasional/bulan (Rp) - Pekerja + Starter EM4 + Karung", en = "Monthly OpEx (IDR) - Labour + Starter EM4 + Sacks"),
  cmp_res_s_day  = c(id = "Kompos padat/hari (kg)", en = "Solid compost/day (kg)"),
  cmp_res_s_mo   = c(id = "Kompos padat/bulan (kg)", en = "Solid compost/month (kg)"),
  cmp_res_l_day  = c(id = "Pupuk cair POC/hari (L)", en = "Liquid fertiliser/day (L)"),
  cmp_note       = c(id = "Proses pengomposan aerobik membutuhkan waktu 21-30 hari. Menghasilkan kompos padat bernutrisi tinggi dan pupuk organik cair (POC) untuk pertanian dan lanskap destinasi wisata.", en = "Aerobic composting takes 21-30 days. Produces nutrient-rich compost and liquid bio-fertiliser (POC) for eco-destination landscapes and agriculture."),
  # ---- Plastik Calculator ----
  pls_calc_t     = c(id = "Kalkulator Usaha Daur Ulang Plastik", en = "Plastic Recycling Business Calculator"),
  pls_input_l    = c(id = "Sampah plastik terpilah (kg/hari)", en = "Sorted plastic input (kg/day)"),
  pls_cap_l      = c(id = "% sampah plastik ditangkap (dari data)", en = "% plastic waste captured (from data)"),
  pls_pct_pet_l  = c(id = "Proporsi botol PET bening (%)", en = "Clear PET bottle share (%)"),
  pls_pct_hdpe_l = c(id = "Proporsi botol HDPE & tutup (%)", en = "HDPE bottle & cap share (%)"),
  pls_yield_l    = c(id = "Yield sortir & cacah bersih (%)", en = "Clean sorted yield (%)"),
  pls_buy_p_l    = c(id = "Harga beli bahan baku sampah (Rp/kg)", en = "Raw scrap buy price (IDR/kg)"),
  pls_price_pet  = c(id = "Harga jual cacahan/press PET (Rp/kg)", en = "PET flakes/bales selling price (IDR/kg)"),
  pls_price_hdpe = c(id = "Harga jual cacahan/press HDPE (Rp/kg)", en = "HDPE flakes/bales selling price (IDR/kg)"),
  pls_capex_l    = c(id = "Modal Awal (Rp) - Mesin Crusher + Baling Press", en = "Initial Investment (IDR) - Crusher + Hydraulic Baling Press"),
  pls_opex_l     = c(id = "Biaya Operasional/bulan (Rp) - Upah Sortir + Listrik + Angkut", en = "Monthly OpEx (IDR) - Labour + Power + Transport"),
  pls_res_pet    = c(id = "Cacahan PET/hari (kg)", en = "PET flakes/day (kg)"),
  pls_res_hdpe   = c(id = "Cacahan HDPE/hari (kg)", en = "HDPE flakes/day (kg)"),
  pls_res_tot_mo = c(id = "Total plastik terolah/bln (kg)", en = "Total plastic recycled/mo (kg)"),
  pls_note       = c(id = "Pencacahan dan pengepresan (baling) memangkas volume sampah plastik hingga 70-80%, menghemat ongkos pengiriman logistik secara drastis ke pabrik daur ulang polimer.", en = "Crushing and baling cuts plastic volume by 70-80%, dramatically reducing logistics and shipping costs to recycling plants."),
  # ---- Compare ----
  cmp_pick    = c(id = "Pilih negara (2–3)", en = "Select countries (2–3)"),
  cmp_metric  = c(id = "Pilih indikator", en = "Select indicator"),
  cmp_title   = c(id = "Perbandingan Antar Negara", en = "Cross-Country Comparison"),
  # ---- Scorecard ----
  sc_title    = c(id = "Kartu Skor Keberlanjutan", en = "Sustainability Scorecard"),
  sc_country  = c(id = "Negara", en = "Country"),
  sc_grade    = c(id = "Nilai", en = "Grade"),
  sc_pct      = c(id = "Persentil", en = "Percentile"),
  sc_avg      = c(id = "Rata-rata Wilayah", en = "Regional Average"),
  sc_note     = c(id = "Nilai A=top 20%, B=20-40%, C=40-60%, D=60-80%, E=bawah 20% dalam wilayah/global.", en = "Grade A=top 20%, B=20-40%, C=40-60%, D=60-80%, E=bottom 20% within region/global."),
  # ---- Simulator ----
  sim_title   = c(id = "Simulator: Bagaimana Jika...?", en = "What-If Simulator"),
  sim_recycle = c(id = "Target daur ulang (%)", en = "Recycling target (%)"),
  sim_compost = c(id = "Target kompos (%)", en = "Composting target (%)"),
  sim_dump    = c(id = "Pengurangan open dump (%)", en = "Open dump reduction (%)"),
  sim_saved   = c(id = "Ton/tahun terhindar dari TPA", en = "Tonnes/year diverted from landfill"),
  sim_trees   = c(id = "Setara pohon diselamatkan (1 ton = 17 pohon)", en = "Equivalent trees saved (1 t = 17 trees)"),
  sim_note    = c(id = "Baseline dari data negara/wilayah terpilih.", en = "Baseline from selected country/region data."),
  sim_before  = c(id = "Kondisi saat ini", en = "Current state"),
  sim_after   = c(id = "Setelah intervensi", en = "After intervention"),
  # ---- Indonesia ----
  idn_title   = c(id = "Indonesia dalam Fokus: Peringkat ASEAN", en = "Indonesia in Focus: ASEAN Rankings"),
  idn_rank    = c(id = "Peringkat Indonesia di ASEAN", en = "Indonesia's ASEAN Ranking"),
  idn_note    = c(id = "ASEAN: Indonesia, Malaysia, Thailand, Filipina, Vietnam, Singapura, Myanmar, Kamboja, Laos, Brunei.", en = "ASEAN: Indonesia, Malaysia, Thailand, Philippines, Vietnam, Singapore, Myanmar, Cambodia, Laos, Brunei."),
  # ---- Glossary ----
  glo_title   = c(id = "Glosarium Istilah Teknis", en = "Technical Glossary"),
  glo_term    = c(id = "Istilah", en = "Term"),
  glo_def     = c(id = "Definisi", en = "Definition")
))

photo_src <- function(base) {
  for (ext in c("jpg", "jpeg", "png", "webp", "JPG", "JPEG", "PNG")) {
    f <- paste0(base, ".", ext)
    if (file.exists(file.path("www", f))) return(f)
  }
  NULL
}
initials <- function(n) {
  w <- strsplit(gsub("[.]", "", n), " ")[[1]]
  paste(toupper(substr(w[seq_len(min(2, length(w)))], 1, 1)), collapse = "")
}

TX <- c(TX, list(
  m_profile = c(id = "Profil Tim", en = "Team Profile"),
  prof_h = c(id = "Pengenalan Profil Penyusun", en = "Meet the Authors"),
  auth_one = c(id = "Penyusun", en = "Author"),
  photo_soon = c(id = "Foto menyusul", en = "Photo coming soon"),
  tt_h = c(id = "Penjelasan Judul", en = "The Title Explained"),
  goal_h = c(id = "Tujuan dan Alur Dashboard", en = "Objectives and Dashboard Flow"),
  tp1_t = c(id = "Analisis Dampak", en = "Impact Analysis"),
  tp2_t = c(id = "Aktivitas Pariwisata", en = "Tourism Activities"),
  tp3_t = c(id = "Lingkungan", en = "Environment"),
  tp4_t = c(id = "Timbulan Sampah", en = "Waste Generation"),
  tp5_t = c(id = "Emisi Karbon", en = "Carbon Emissions"),
  tp6_t = c(id = "Kawasan Wisata", en = "Tourism Areas")
))

# ============================================================
# ============================================================
options(shiny.maxRequestSize = 50 * 1024^2)
can_write <- function(f) tryCatch({ con <- file(f, "a"); close(con); TRUE },
                                  error = function(e) FALSE, warning = function(w) FALSE)
pick_data_dir <- function() {
  cands <- c("data", tryCatch(tools::R_user_dir("eco_wisata_dashboard", "data"), error = function(e) NULL), file.path(tempdir(), "data"))
  for (d in cands) {
    suppressWarnings(dir.create(d, recursive = TRUE, showWarnings = FALSE))
    if (dir.exists(d) && can_write(file.path(d, "articles.csv"))) return(d)
  }
  tempdir()
}
DATA_DIR <- pick_data_dir()
suppressWarnings(dir.create(file.path("www", "artikel"), recursive = TRUE, showWarnings = FALSE))
addResourcePath("pdfsumber", normalizePath(file.path("www", "artikel")))
ARTICLE_FILE <- file.path(DATA_DIR, "articles.csv")
ART_COLS <- c("id", "title", "authors", "year", "type", "link", "pdf", "note", "added", "topic")
REMOVED_FILE <- file.path(DATA_DIR, "articles_removed.txt")
TOPICS <- c("Karbon / Carbon", "Sampah / Waste", "Umum / General")
INCOMPLETE <- "[Lengkapi judul]"

ARTICLE_SEED <- data.frame(
  id = paste0("seed", 1:7),
  title = c("Drivers of global tourism carbon emissions",
            "What a Waste 3.0: Global Snapshot of Solid Waste Management toward Circularity until 2050",
            "The carbon footprint of global tourism",
            "The impact of tourism and seasonality on different types of municipal solid waste (MSW) generation: The case of Ibiza",
            "Assessing plastic use and pollution within the tourism sector in Indonesia",
            "Identifying the Carbon Emissions Damage to International Tourism: Turn a Blind Eye",
            "Pathway to zero emissions in global tourism: opportunities, challenges, and implications"),
  authors = c("Sun, Y.-Y., Faturay, F., Lenzen, M., G\u00f6ssling, S., & Higham, J.",
              "Cook, E., Ionkova, K., Bhada-Tata, P., Yadav, S., & van Woerden, F.",
              "Lenzen, M., Sun, Y.-Y., Faturay, F., Ting, Y.-P., Geschke, A., & Malik, A.",
              "Arbul\u00fa, I., Rey-Maquieira, J., & Sastre, F.",
              "UNDP Indonesia",
              "Anser, M. K., Yousaf, Z., Awan, U., Nassani, A. A., Qazi Abro, M. M., & Zaman, K.",
              "Peeters, P., Papp, B., dkk. (daftar lengkap: lihat tautan)"),
  year = c("2024", "2026", "2018", "2024", "2026", "2020", "2024"),
  type = c("Jurnal / Journal", "Laporan / Report", "Jurnal / Journal", "Jurnal / Journal", "Laporan / Report",
           "Jurnal / Journal", "Jurnal / Journal"),
  link = c("https://www.nature.com/articles/s41467-024-54582-7",
           "https://www.worldbank.org/en/publication/what-a-waste",
           "https://doi.org/10.1038/s41558-018-0141-x",
           "https://doi.org/10.1016/j.heliyon.2024.e33894",
           "https://www.undp.org/node/603126",
           "https://www.mdpi.com/2071-1050/12/5/1937",
           "https://www.tandfonline.com/doi/full/10.1080/09669582.2024.2367513"),
  pdf = "",
  note = c("Sumber data emisi karbon wisata dashboard ini. Emisi wisata global tumbuh sekitar 3,5% per tahun pada 2009-2019 dan mencapai 5,2 Gt CO2-e pada 2019. PDF langsung: https://www.nature.com/articles/s41467-024-54582-7.pdf",
           "Sumber data timbulan, komposisi, dan pengolahan sampah dari 217 negara dan wilayah.",
           "Studi pendahulu yang menghitung jejak karbon wisata global 2009-2013 (sekitar 8% emisi gas rumah kaca dunia). Dasar metode dan pembanding.",
           "Memisahkan pengaruh penduduk lokal dan wisatawan terhadap timbulan sampah dengan model STIRPAT. Mendukung analisis hubungan pariwisata dan sampah.",
           "Laporan konteks Indonesia tentang penggunaan plastik dan pencemarannya di sektor pariwisata. Mendukung peluang bisnis daur ulang plastik.",
           "Panel 132 negara (1995-2018): kerusakan akibat emisi karbon menurunkan kunjungan wisatawan mancanegara dan penerimaan pariwisata. Sustainability 12(5), 1937.",
           "Menyusun skenario menuju emisi nol pariwisata global dengan model system dynamics dan 45 pendekatan kebijakan. Journal of Sustainable Tourism 32(9)."),
  added = "2026-11-25",
  topic = c("Karbon / Carbon", "Sampah / Waste", "Karbon / Carbon", "Sampah / Waste", "Sampah / Waste",
            "Karbon / Carbon", "Karbon / Carbon"),
  stringsAsFactors = FALSE)

norm_link <- function(x) {
  x <- tolower(trimws(x)); x <- sub("[?#].*$", "", x); x <- sub("/+$", "", x)
  x <- sub("^https?://(www[.])?", "", x); x <- sub("^(dx[.])?doi[.]org/", "doi:", x); x
}
write_articles <- function(d) tryCatch(write.csv(d, ARTICLE_FILE, row.names = FALSE, fileEncoding = "UTF-8"),
                                       error = function(e) message("Tidak bisa menyimpan articles.csv: ", conditionMessage(e)),
                                       warning = function(w) message("Tidak bisa menyimpan articles.csv: ", conditionMessage(w)))

sync_articles <- function(d) {
  removed <- if (file.exists(REMOVED_FILE)) readLines(REMOVED_FILE, warn = FALSE) else character(0)
  for (i in seq_len(nrow(ARTICLE_SEED))) {
    sd <- ARTICLE_SEED[i, , drop = FALSE]
    if (sd$id %in% removed) next
    j <- which(d$id == sd$id)
    if (length(j) == 0) {
      if (!(norm_link(sd$link) %in% norm_link(d$link))) d <- rbind(d, sd)
    } else {
      for (cn in setdiff(ART_COLS, "id")) if (!nzchar(d[j[1], cn]) && nzchar(sd[[cn]])) d[j[1], cn] <- sd[[cn]]
    }
  }
  d <- d[!(d$id %in% paste0("seed", 8:15)), , drop = FALSE]
  nl <- norm_link(d$link)
  d[!(nzchar(d$link) & duplicated(nl)), , drop = FALSE]
}

read_articles <- function() {
  d <- if (file.exists(ARTICLE_FILE))
    tryCatch(read.csv(ARTICLE_FILE, colClasses = "character", na.strings = character(0), stringsAsFactors = FALSE,
                      fileEncoding = "UTF-8", encoding = "UTF-8"), error = function(e) ARTICLE_SEED[0, ])
  else ARTICLE_SEED[0, ]
  for (cn in setdiff(ART_COLS, names(d))) d[[cn]] <- character(nrow(d))
  d <- sync_articles(d[, ART_COLS, drop = FALSE])
  write_articles(d)
  d
}

DATA_SOURCES <- list(
  list(name = "Drivers of global tourism carbon emissions (Source Data)",
       provider = "Sun, Faturay, Lenzen, G\u00f6ssling & Higham. Nature Communications 15, 10384 (2024)",
       desc_id = "Estimasi jejak karbon wisata 175 negara untuk 2009-2019 dengan model input-output yang diperluas secara lingkungan (EEIO), termasuk pendorong perubahannya.",
       desc_en = "Tourism carbon footprint estimates for 175 countries over 2009-2019 using environmentally extended input-output (EEIO) modelling, including the drivers of change.",
       license = "Artikel: CC BY-NC-ND 4.0",
       file = "41467_2024_54582_MOESM4_ESM.xlsx (sheet: Figure 1, Figure 2, Figure 4, Decomposition result)",
       used_id = "Emisi karbon wisata (RBA dan DBA), pendorong emisi, emisi per kapita vs PDB.",
       used_en = "Tourism carbon (RBA and DBA), emission drivers, per-capita emission vs GDP.",
       links = list(c("Artikel Nature", "https://www.nature.com/articles/s41467-024-54582-7"),
                    c("DOI", "https://doi.org/10.1038/s41467-024-54582-7")),
       cite = "Sun, Y.-Y., Faturay, F., Lenzen, M., G\u00f6ssling, S., & Higham, J. (2024). Drivers of global tourism carbon emissions. Nature Communications, 15, 10384. https://doi.org/10.1038/s41467-024-54582-7"),
  list(name = "What a Waste 3.0 - Country Dataset",
       provider = "Cook, Ionkova, Bhada-Tata, Yadav & van Woerden. World Bank (2026)",
       desc_id = "Data global tentang timbulan, komposisi, pengumpulan, dan pengolahan sampah padat perkotaan dari 217 negara dan wilayah, termasuk proyeksi sampai 2050.",
       desc_en = "Global data on municipal solid waste generation, composition, collection and treatment for 217 countries and economies, including projections to 2050.",
       license = "Dataset: CC BY 4.0 (World Bank Data Catalog)",
       file = "What_a_Waste_3_0_COUNTRY_Dataset___Codebook.xlsx (sheet: Country dataset)",
       used_id = "Timbulan sampah, proyeksi 2022-2050, komposisi, pengolahan, cakupan pengumpulan, EPR, peluang bisnis, regresi.",
       used_en = "Waste generation, 2022-2050 projections, composition, treatment, collection coverage, EPR, business opportunities, regression.",
       links = list(c("Halaman laporan / Report page", "https://www.worldbank.org/en/publication/what-a-waste"),
                    c("Portal data / Data portal", "https://data360.worldbank.org/en/dataset/WB_WAW"),
                    c("Katalog data / Data catalog", "https://datacatalog.worldbank.org/search/dataset/0039597"),
                    c("DOI laporan / Report DOI", "https://doi.org/10.1596/978-1-4648-2309-1")),
       cite = "Cook, E., Ionkova, K., Bhada-Tata, P., Yadav, S., & van Woerden, F. (2026). What a Waste 3.0: Global snapshot of solid waste management toward circularity until 2050. World Bank. https://doi.org/10.1596/978-1-4648-2309-1"))

HEAT_SEQ <- list(c(0, "#f2fcfa"), c(.25, "#8fe9d9"), c(.5, "#9b87f5"), c(.75, "#d046f2"), c(1, "#7b1fa2"))
HEAT_DIV <- list(c(0, "#17c3a5"), c(.25, "#8ceedb"), c(.5, "#f7f3fd"), c(.75, "#e79bf9"), c(1, "#a21fd0"))

TX <- c(TX, list(
  m_articles = c(id = "Sumber Artikel", en = "Article Sources"),
  m_sources = c(id = "Sumber", en = "Sources"),
  art_add = c(id = "Tambah Artikel", en = "Add Article"),
  art_title = c(id = "Judul artikel", en = "Article title"),
  art_authors = c(id = "Penulis / lembaga", en = "Authors / organisation"),
  art_year = c(id = "Tahun terbit", en = "Year"),
  art_type = c(id = "Jenis", en = "Type"),
  art_link = c(id = "Tautan (URL atau DOI)", en = "Link (URL or DOI)"),
  art_pdf = c(id = "Unggah PDF (opsional)", en = "Upload PDF (optional)"),
  art_pdf_btn = c(id = "Pilih PDF", en = "Choose PDF"),
  art_pdf_ph = c(id = "Belum ada file", en = "No file yet"),
  art_note = c(id = "Catatan: mengapa artikel ini relevan?", en = "Note: why is this article relevant?"),
  art_save = c(id = "Simpan artikel", en = "Save article"),
  art_list = c(id = "Daftar Artikel Pendukung", en = "Supporting Articles"),
  art_search = c(id = "Cari judul, penulis, atau catatan", en = "Search title, author or note"),
  art_open_link = c(id = "Buka tautan", en = "Open link"),
  art_open_pdf = c(id = "Buka PDF", en = "Open PDF"),
  art_del = c(id = "Hapus", en = "Delete"),
  art_del_t = c(id = "Hapus artikel?", en = "Delete article?"),
  art_del_q = c(id = "Artikel ini (dan file PDF-nya, jika ada) akan dihapus permanen.", en = "This article (and its PDF file, if any) will be permanently deleted."),
  art_cancel = c(id = "Batal", en = "Cancel"),
  art_saved = c(id = "Artikel tersimpan.", en = "Article saved."),
  art_deleted = c(id = "Artikel dihapus.", en = "Article deleted."),
  art_need = c(id = "Isi judul, lalu isi tautan atau unggah PDF.", en = "Enter a title, then a link or upload a PDF."),
  art_badlink = c(id = "Tautan harus diawali http://, https://, atau berupa DOI (10.xxxx/...).", en = "Link must start with http://, https:// or be a DOI (10.xxxx/...)."),
  art_notpdf = c(id = "File harus berformat PDF.", en = "File must be a PDF."),
  art_empty = c(id = "Belum ada artikel yang cocok.", en = "No matching articles yet."),
  art_hint = c(id = "Lima artikel awal tautannya sudah diperiksa. Baca isinya sendiri sebelum dikutip di laporan, dan tambahkan artikel lain yang Anda temukan.",
               en = "The five starter articles have verified links. Read them yourself before citing, and add other articles you find."),
  art_refs = c(id = "Daftar Pustaka (otomatis)", en = "Reference List (automatic)"),
  art_preview = c(id = "Pratinjau PDF", en = "PDF Preview"),
  art_pick = c(id = "Pilih PDF", en = "Choose PDF"),
  art_nopdf = c(id = "Belum ada PDF yang diunggah. Gunakan formulir di kiri.", en = "No PDF uploaded yet. Use the form on the left."),
  art_dl = c(id = "Unduh daftar (CSV)", en = "Download list (CSV)"),
  art_dl_refs = c(id = "Unduh daftar pustaka (TXT)", en = "Download references (TXT)"),
  src_why_t = c(id = "Mengapa Data Ini Dapat Dipercaya", en = "Why This Data Can Be Trusted"),
  src_cards_t = c(id = "Rincian Sumber Data", en = "Data Source Details"),
  src_license = c(id = "Lisensi", en = "Licence"),
  src_file = c(id = "File yang dipakai", en = "File used"),
  src_used = c(id = "Dipakai untuk", en = "Used for"),
  src_cite = c(id = "Cara mengutip", en = "How to cite"),
  src_access = c(id = "Diakses: 23 November 2026", en = "Accessed: 23 November 2026"),
  src_map_t = c(id = "Peta Variabel ke Sumber", en = "Variable-to-Source Map"),
  src_var = c(id = "Variabel di dashboard", en = "Dashboard variable"),
  src_src = c(id = "Sumber", en = "Source"),
  src_loc = c(id = "Lokasi di file", en = "Location in file"),
  src_chk_t = c(id = "Pemeriksaan Silang Angka", en = "Cross-check of Figures"),
  src_ind = c(id = "Indikator", en = "Indicator"),
  src_dash = c(id = "Di dashboard", en = "In dashboard"),
  src_pub = c(id = "Di publikasi", en = "In publication"),
  src_status = c(id = "Status", en = "Status"),
  src_ref = c(id = "Pembanding", en = "Reference"),
  ok_l = c(id = "Cocok", en = "Match"),
  diff_l = c(id = "Berbeda", en = "Differs")
))

TX <- c(TX, list(
  art_topic = c(id = "Topik", en = "Topic"),
  art_all = c(id = "Semua", en = "All"),
  art_edit = c(id = "Edit", en = "Edit"),
  art_edit_t = c(id = "Edit artikel", en = "Edit article"),
  art_update = c(id = "Simpan perubahan", en = "Save changes"),
  art_updated = c(id = "Perubahan tersimpan.", en = "Changes saved."),
  art_incomplete = c(id = "Lengkapi judul dan penulis", en = "Complete title and authors"),
  src_tab_data = c(id = "Sumber Data", en = "Data Sources"),
  src_tab_art = c(id = "Artikel Pendukung", en = "Supporting Articles"),
  src_pending = c(id = "Belum dipakai di dashboard", en = "Not yet used in dashboard"),
  src_used_badge = c(id = "Dipakai di dashboard", en = "Used in dashboard"),
  brand_sub = c(id = "Jelajahi \u2022 Analisis \u2022 Lestarikan", en = "Explore \u2022 Analyse \u2022 Sustain"),
  theme_dark = c(id = "Gelap", en = "Dark"),
  theme_light = c(id = "Terang", en = "Light")
))

# ============================================================
# 3. CSS  (dua tema: gelap & terang, dari dua gambar dashboard)
# ============================================================
# ---- Ikon garis bertema lingkungan (gaya gambar referensi) ----
ECO_ICONS <- list(
  hands = "<path d='M32 5c9 3 13 12 8 20-9 0-15-7-8-20z'/><path d='M32 9v20'/><path d='M12 27c0-3 4-3 4 0v13c0 3 2 6 6 8v11'/><path d='M12 27v9'/><path d='M52 27c0-3-4-3-4 0v13c0 3-2 6-6 8v11'/><path d='M52 27v9'/>",
  globe = "<circle cx='28' cy='34' r='19'/><ellipse cx='28' cy='34' rx='8' ry='19'/><path d='M9 34h38M12 24h32M12 44h32M28 15v38'/><rect x='50' y='14' width='7' height='30' rx='3.5'/><circle cx='53.5' cy='48' r='5.5'/><path d='M53.5 20v26'/>",
  co2 = "<path d='M16 46h31a10 10 0 0 0 1.5-19.9A14 14 0 0 0 21 29a8.5 8.5 0 0 0-5 17z'/><text x='32' y='44' font-size='12' font-weight='700' text-anchor='middle' fill='currentColor' stroke='none' font-family='Arial,sans-serif'>CO<tspan font-size='7' dy='3'>2</tspan></text>",
  bulb = "<path d='M32 7a17 17 0 0 0-10.5 30.4c2 1.7 3 3.6 3 6.6h15c0-3 1-4.900 3-6.600A17 17 0 0 0 32 7z'/><path d='M25 49h14M26.500 54h11'/><path d='M32 40V20'/><path d='M32 20c-7 2-9 9-6.500 13 4.500 0 6.500-2.500 6.500-5'/><path d='M32 20c7 2 9 9 6.500 13-4.500 0-6.500-2.500-6.500-5'/>",
  eco = "<path d='%s'/><circle cx='32' cy='32' r='16'/><text x='32' y='36.500' font-size='11' font-weight='700' text-anchor='middle' fill='currentColor' stroke='none' font-family='Arial,sans-serif'>ECO</text>",
  bear = "<path d='M9 38c0-8 6-12 14-12 6 0 10-3 15-4 3-4 9-4 12-1l7 4-2 4-6 1c-1 4-3 6-6 7'/><path d='M44 34v12M36 36v10M21 36v10M13 38v8'/><circle cx='49' cy='24' r='1.2' fill='currentColor'/><path d='M5 47h54l-7 8-13 4-10-5-12 3z'/>",
  cycle = "<path d='M10 30A22 22 0 0 1 46 14'/><path d='M47 6v10H37'/><path d='M54 34A22 22 0 0 1 18 50'/><path d='M17 58V48h10'/><path d='M32 22c5.500 7 9 11 9 15a9 9 0 0 1-18 0c0-4 3.500-8 9-15z'/>",
  bin = "<path d='M12 14h40'/><path d='M22 14v-4h20v4'/><path d='M17 14l3 40c0 3 2 5 5 5h14c3 0 5-2 5-5l3-40'/><circle cx='17' cy='54' r='5.500'/><circle cx='17' cy='54' r='1.500'/><path d='M27 36l5-9 5 9M25 41h14M29.500 30l-2 4M35 30l2 4'/>",
  sprout = "<path d='M32 56V36'/><path d='M32 36c0-13 8-22 22-22 0 13-8 22-22 22z'/><path d='M32 42c0-9-6-14-16-14 0 9 6 14 16 14z'/><path d='M10 56h44'/><path d='M18 56c0-4 4-5 7-4M40 56c1-4 5-5 8-3'/>")
ECO_ICONS[["eco"]] <- sprintf(ECO_ICONS[["eco"]], "M59.6 32.0 L59.5 32.7 L59.1 33.4 L58.4 34.1 L57.7 34.7 L56.8 35.3 L55.9 35.8 L55.1 36.3 L54.4 36.8 L53.9 37.3 L53.6 37.8 L53.6 38.4 L53.8 39.1 L54.1 39.8 L54.6 40.7 L55.1 41.6 L55.6 42.5 L55.9 43.4 L56.1 44.3 L56.1 45.1 L55.9 45.8 L55.4 46.4 L54.7 46.8 L53.9 47.0 L52.9 47.2 L51.8 47.2 L50.8 47.2 L49.8 47.2 L49.0 47.3 L48.3 47.5 L47.8 47.8 L47.5 48.3 L47.3 49.0 L47.2 49.8 L47.2 50.8 L47.2 51.8 L47.2 52.9 L47.0 53.9 L46.8 54.7 L46.4 55.4 L45.8 55.9 L45.1 56.1 L44.3 56.1 L43.4 55.9 L42.5 55.6 L41.6 55.1 L40.7 54.6 L39.8 54.1 L39.1 53.8 L38.4 53.6 L37.8 53.6 L37.3 53.9 L36.8 54.4 L36.3 55.1 L35.8 55.9 L35.3 56.8 L34.7 57.7 L34.1 58.4 L33.4 59.1 L32.7 59.5 L32.0 59.6 L31.3 59.5 L30.6 59.1 L29.9 58.4 L29.3 57.7 L28.7 56.8 L28.2 55.9 L27.7 55.1 L27.2 54.4 L26.7 53.9 L26.2 53.6 L25.6 53.6 L24.9 53.8 L24.2 54.1 L23.3 54.6 L22.4 55.1 L21.5 55.6 L20.6 55.9 L19.7 56.1 L18.9 56.1 L18.2 55.9 L17.6 55.4 L17.2 54.7 L17.0 53.9 L16.8 52.9 L16.8 51.8 L16.8 50.8 L16.8 49.8 L16.7 49.0 L16.5 48.3 L16.2 47.8 L15.7 47.5 L15.0 47.3 L14.2 47.2 L13.2 47.2 L12.2 47.2 L11.1 47.2 L10.1 47.0 L9.3 46.8 L8.6 46.4 L8.1 45.8 L7.9 45.1 L7.9 44.3 L8.1 43.4 L8.4 42.5 L8.9 41.6 L9.4 40.7 L9.9 39.8 L10.2 39.1 L10.4 38.4 L10.4 37.8 L10.1 37.3 L9.6 36.8 L8.9 36.3 L8.1 35.8 L7.2 35.3 L6.3 34.7 L5.6 34.1 L4.9 33.4 L4.5 32.7 L4.4 32.0 L4.5 31.3 L4.9 30.6 L5.6 29.9 L6.3 29.3 L7.2 28.7 L8.1 28.2 L8.9 27.7 L9.6 27.2 L10.1 26.7 L10.4 26.2 L10.4 25.6 L10.2 24.9 L9.9 24.2 L9.4 23.3 L8.9 22.4 L8.4 21.5 L8.1 20.6 L7.9 19.7 L7.9 18.9 L8.1 18.2 L8.6 17.6 L9.3 17.2 L10.1 17.0 L11.1 16.8 L12.2 16.8 L13.2 16.8 L14.2 16.8 L15.0 16.7 L15.7 16.5 L16.2 16.2 L16.5 15.7 L16.7 15.0 L16.8 14.2 L16.8 13.2 L16.8 12.2 L16.8 11.1 L17.0 10.1 L17.2 9.3 L17.6 8.6 L18.2 8.1 L18.9 7.9 L19.7 7.9 L20.6 8.1 L21.5 8.4 L22.4 8.9 L23.3 9.4 L24.2 9.9 L24.9 10.2 L25.6 10.4 L26.2 10.4 L26.7 10.1 L27.2 9.6 L27.7 8.9 L28.2 8.1 L28.7 7.2 L29.3 6.3 L29.9 5.6 L30.6 4.9 L31.3 4.5 L32.0 4.4 L32.7 4.5 L33.4 4.9 L34.1 5.6 L34.7 6.3 L35.3 7.2 L35.8 8.1 L36.3 8.9 L36.8 9.6 L37.3 10.1 L37.8 10.4 L38.4 10.4 L39.1 10.2 L39.8 9.9 L40.7 9.4 L41.6 8.9 L42.5 8.4 L43.4 8.1 L44.3 7.9 L45.1 7.9 L45.8 8.1 L46.4 8.6 L46.8 9.3 L47.0 10.1 L47.2 11.1 L47.2 12.2 L47.2 13.2 L47.2 14.2 L47.3 15.0 L47.5 15.7 L47.8 16.2 L48.3 16.5 L49.0 16.7 L49.8 16.8 L50.8 16.8 L51.8 16.8 L52.9 16.8 L53.9 17.0 L54.7 17.2 L55.4 17.6 L55.9 18.2 L56.1 18.9 L56.1 19.7 L55.9 20.6 L55.6 21.5 L55.1 22.4 L54.6 23.3 L54.1 24.2 L53.8 24.9 L53.6 25.6 L53.6 26.2 L53.9 26.7 L54.4 27.2 L55.1 27.7 L55.9 28.2 L56.8 28.7 L57.7 29.3 L58.4 29.9 L59.1 30.6 L59.5 31.3 L59.6 32.0Z")
eco_svg <- function(name, size = 44, cls = "eco-ic", sw = 2.4)
  HTML(sprintf("<svg class='%s' width='%s' height='%s' viewBox='0 0 64 64' fill='none' stroke='currentColor' stroke-width='%s' stroke-linecap='round' stroke-linejoin='round' aria-hidden='true'>%s</svg>",
               cls, size, size, sw, ECO_ICONS[[name]]))

LEAF_SVG <- "<svg viewBox='0 0 40 40' width='38' height='38'><path d='M6 22c0-10 8-16 22-16 0 12-6 20-16 20-2 0-4-1-6-4z' fill='#22c55e'/><path d='M10 30c4-8 10-14 18-18' stroke='#fff' stroke-width='2' fill='none' stroke-linecap='round'/><path d='M22 20c-2-8 1-13 8-14' stroke='#7c3aed' stroke-width='3' fill='none' stroke-linecap='round'/></svg>"

# ilustrasi banner (candi di tepi danau, gunung, pesawat) dan ilustrasi sidebar (bumi, bukit)

TX <- c(TX, list(
  m_sources_about = c(id = "Sumber / Tentang", en = "Sources / About"),
  tent_h = c(id = "Tentang", en = "About")
))

APP_CSS <- "
body.theme-dark{--bg:#12071f;--panel:linear-gradient(135deg,#2a1247 0%,#1a0b30 100%);--side:#160828;--border:rgba(190,120,255,.28);--text:#f3eaff;--muted:#b9a4dc;--accent:#e040fb;--accent2:#2ee6c5;--dotoff:rgba(255,255,255,.14);--glow:0 0 26px rgba(224,64,251,.16);--input:#22103b;}
body.theme-light{--bg:#eceefd;--panel:#ffffff;--side:#f8f7ff;--border:rgba(124,77,255,.20);--text:#2b2150;--muted:#6f6a96;--accent:#a62bd6;--accent2:#1fbfa8;--dotoff:rgba(124,77,255,.16);--glow:0 8px 22px rgba(124,77,255,.12);--input:#ffffff;}
body{font-family:'Segoe UI',Roboto,Helvetica,Arial,sans-serif;}
.content-wrapper,.right-side{background:var(--bg)!important;}
.main-header .logo,.main-header .navbar{background:var(--side)!important;color:var(--text)!important;border-bottom:1px solid var(--border)!important;}
.main-header .logo{font-weight:700;letter-spacing:.5px;}
.main-header .sidebar-toggle{color:var(--text)!important;}
.main-sidebar,.left-side{background:var(--side)!important;border-right:1px solid var(--border);}
.sidebar-menu>li>a{color:var(--muted)!important;border-left:3px solid transparent;margin:3px 10px;border-radius:10px;}
.sidebar-menu>li.active>a,.sidebar-menu>li>a:hover{background:linear-gradient(90deg,#e040fb,#7c4dff)!important;color:#fff!important;}
.sb-filters{padding:6px 16px;color:var(--muted);} .sb-filters h5{letter-spacing:2px;font-size:11px;color:var(--muted);}
.box{background:var(--panel)!important;border:1px solid var(--border)!important;border-top:1px solid var(--border)!important;border-radius:18px;box-shadow:var(--glow);color:var(--text);}
.box-header{border-bottom:none!important;} .box-header .box-title{color:var(--text);font-weight:600;font-size:14px;}
label,.control-label,.radio label,.checkbox label{color:var(--text)!important;font-weight:500;}
.sb-filters label{color:var(--muted)!important;}
.form-control,.selectize-input,.selectize-dropdown{background:var(--input)!important;color:var(--text)!important;border:1px solid var(--border)!important;box-shadow:none!important;}
.selectize-dropdown .active{background:var(--accent)!important;color:#fff!important;}
.selectize-input input{color:var(--text)!important;}
.hdr-ctl .form-group{margin:8px 14px 0 0;} .hdr-ctl label{color:var(--text)!important;font-size:12px;}
/* Hero dengan background wisata */
.hero{background:linear-gradient(120deg,#4a0e8f 0%,#7c1fb0 40%,#c02ee0 70%,rgba(106,61,240,.9) 100%);position:relative;overflow:hidden;border-radius:18px;padding:20px 24px;margin-bottom:16px;color:#fff;box-shadow:0 8px 32px rgba(160,40,220,.4);min-height:110px;}
.hero-bg-img{position:absolute;right:0;top:0;bottom:0;width:35%;background:url('https://images.unsplash.com/photo-1555400038-63f5ba517a47?w=400') center/cover no-repeat;opacity:0.35;border-radius:0 18px 18px 0;}
.hero-content{position:relative;z-index:2;}
.hero-title{font-size:22px;font-weight:800;line-height:1.3;} .hero-sub{font-size:13px;opacity:.85;margin-top:5px;}
.hero-meta{font-size:11.5px;margin-top:8px;opacity:.9;display:flex;gap:16px;flex-wrap:wrap;} .hero-meta span{display:flex;align-items:center;gap:5px;}
/* KPI cards yang lebih informatif */
.kpi-card{border:1px solid var(--border);border-radius:16px;padding:14px 16px;background:rgba(160,80,240,.08);margin-bottom:10px;display:flex;align-items:flex-start;gap:12px;}
.kpi-icon{width:44px;height:44px;border-radius:12px;display:flex;align-items:center;justify-content:center;font-size:22px;flex:0 0 44px;}
.kpi-info{flex:1;}
.kpi-val{font-size:24px;font-weight:800;color:var(--text);line-height:1.1;}
.kpi-lbl{font-size:11px;color:var(--muted);margin-top:2px;}
.kpi-change{font-size:11.5px;color:var(--accent2);font-weight:600;margin-top:3px;}
.kpi-scope{font-size:10px;color:var(--muted);border-top:1px solid var(--border);padding-top:5px;margin-top:6px;}
/* Insight box */
.insight-box{border:1px solid var(--border);border-radius:16px;padding:14px;background:rgba(160,80,240,.08);}
.insight-title{font-size:14px;font-weight:700;color:var(--text);margin-bottom:10px;}
.insight-item{display:flex;gap:8px;align-items:flex-start;margin-bottom:10px;font-size:12.5px;color:var(--text);line-height:1.5;}
.insight-dot{width:8px;height:8px;border-radius:50%;background:var(--accent2);flex:0 0 8px;margin-top:5px;}
/* Sumber data per viz */
.viz-source{color:var(--muted);font-size:11px;margin-top:4px;font-style:italic;}
/* Row spacing */
.row{margin-bottom:4px;}
.kpi-body{padding:0 4px;} .kpi-label{color:var(--muted);font-size:12px;} .kpi-big{font-size:34px;font-weight:700;color:var(--text);line-height:1.1;margin:2px 0 8px;}
.kpi-row{display:flex;justify-content:space-between;font-size:12.5px;color:var(--muted);padding:2px 0;} .kpi-row strong{color:var(--text);}
.dotrow{display:flex;align-items:center;justify-content:space-between;margin:9px 0;color:var(--text);font-size:13px;}
.dots{display:flex;gap:4px;} .dot{width:11px;height:11px;border-radius:50%;background:var(--dotoff);} .dot.on{background:var(--accent);box-shadow:0 0 8px var(--accent);}
.dotnote{color:var(--muted);font-size:11px;margin-top:6px;}
.stat{display:inline-block;min-width:130px;margin:0 10px 8px 0;padding:10px 14px;border-radius:14px;border:1px solid var(--border);background:rgba(160,80,240,.10);}
.stat .v{font-size:22px;font-weight:700;color:var(--text);} .stat .l{font-size:11px;color:var(--muted);}
.opp-two{grid-template-columns:repeat(auto-fit,minmax(320px,1fr));} .opp-num{width:30px;height:30px;border-radius:50%;background:linear-gradient(135deg,#7c4dff,#e040fb);color:#fff;font-weight:800;display:flex;align-items:center;justify-content:center;margin-bottom:6px;}
.opp-grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(270px,1fr));gap:12px;}
.opp-card{border:1px solid var(--border);border-radius:16px;padding:14px 16px;background:rgba(160,80,240,.08);}
.opp-card h4{margin:0 0 6px;color:var(--accent);font-size:15px;font-weight:700;} .opp-card p{margin:0;color:var(--text);font-size:12.5px;line-height:1.5;}
.note{color:var(--muted);font-size:12px;} .txt{color:var(--text);font-size:13.5px;line-height:1.6;}
table.dataTable,.dataTables_wrapper,.dataTables_wrapper label,.dataTables_info{color:var(--text)!important;}
table.dataTable tbody tr,table.dataTable tbody td{background:transparent!important;color:var(--text)!important;}
.dataTables_wrapper .dataTables_paginate .paginate_button{color:var(--text)!important;}
.btn-eco{background:linear-gradient(90deg,#e040fb,#7c4dff);color:#fff!important;border:none;border-radius:10px;margin:4px 6px 4px 0;}
.hero-auth{margin-top:8px;font-size:12px;} .hero-auth .lbl{opacity:.85;margin-right:6px;}
.hero-auth .chip{display:inline-block;background:rgba(255,255,255,.18);border:1px solid rgba(255,255,255,.28);border-radius:20px;padding:3px 12px;margin:4px 6px 0 0;font-size:12px;}
.opp-card details{margin-top:8px;font-size:12.5px;} .opp-card summary{cursor:pointer;color:var(--accent2);font-weight:600;} .opp-card details p{margin:6px 0 0;}
.auth-grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(230px,1fr));gap:12px;margin:10px 0;}
.auth-card{border:1px solid var(--border);border-radius:16px;padding:14px 16px;background:rgba(160,80,240,.08);} .auth-card .n{font-weight:700;color:var(--text);font-size:15px;} .auth-card .m{color:var(--muted);font-size:12.5px;margin-top:3px;}
.prof{text-align:center;padding:4px 0 8px;}
.ring{--ringoff:var(--dotoff);width:170px;height:170px;border-radius:50%;padding:9px;margin:6px auto 14px;background:conic-gradient(var(--ring) 0 82%,var(--ringoff) 82% 100%);}
.face{width:100%;height:100%;border-radius:50%;overflow:hidden;background:var(--input);display:flex;align-items:center;justify-content:center;}
.face img{width:100%;height:100%;object-fit:cover;}
.ph{display:flex;flex-direction:column;align-items:center;} .ph .ini{font-size:42px;font-weight:700;color:var(--text);} .ph .soon{font-size:11px;color:var(--muted);margin-top:2px;}
.pname{font-size:17px;font-weight:700;color:var(--text);} .pmeta{color:var(--muted);font-size:13px;margin-top:3px;}
.pchips{margin-top:10px;} .pchip{display:inline-block;margin:0 4px;padding:3px 12px;border-radius:20px;border:1px solid var(--border);background:rgba(160,80,240,.12);color:var(--text);font-size:12px;}
.quote{border-left:4px solid var(--accent);padding:8px 14px;margin-bottom:14px;color:var(--text);font-style:italic;background:rgba(160,80,240,.08);border-radius:0 12px 12px 0;}
.goal-list{color:var(--text);font-size:13.5px;line-height:1.7;padding-left:20px;}
.art-list{display:grid;gap:12px;margin-top:10px;} .art-card{border:1px solid var(--border);border-radius:16px;padding:14px 16px;background:rgba(160,80,240,.08);}
.art-card h4{margin:4px 0;color:var(--text);font-size:15px;font-weight:700;line-height:1.35;} .art-type{display:inline-block;font-size:10.5px;letter-spacing:1px;text-transform:uppercase;color:var(--accent2);font-weight:700;}
.art-meta{color:var(--muted);font-size:12.5px;} .art-card p{color:var(--text);font-size:12.5px;margin:6px 0;} .art-btns{margin-top:8px;} .art-btns .btn{margin-right:6px;} .art-del{color:var(--muted);font-size:12px;margin-left:4px;}
.ref-list p{padding-left:26px;text-indent:-26px;color:var(--text);font-size:13px;line-height:1.55;margin:0 0 8px;}
.tbl{width:100%;border-collapse:collapse;font-size:13px;color:var(--text);} .tbl th{text-align:left;color:var(--muted);font-weight:600;font-size:11.5px;letter-spacing:.5px;padding:8px 10px;} .tbl td{border-top:1px solid var(--border);padding:9px 10px;vertical-align:top;} .tbl a{color:var(--accent2);}
.badge-ok,.badge-diff{display:inline-block;padding:2px 10px;border-radius:20px;font-size:11.5px;font-weight:700;} .badge-ok{background:rgba(46,230,197,.18);color:var(--accent2);border:1px solid var(--accent2);} .badge-diff{background:rgba(224,64,251,.16);color:var(--accent);border:1px solid var(--accent);}
.cite{background:rgba(160,80,240,.10);border-left:3px solid var(--accent);border-radius:0 10px 10px 0;padding:8px 12px;margin:8px 0;font-size:12px;color:var(--text);}
.src-card h4{margin:0 0 4px;color:var(--accent);font-size:16px;font-weight:700;} .src-card .m{color:var(--muted);font-size:12.5px;margin-bottom:8px;} .src-card p{color:var(--text);font-size:13px;margin:6px 0;} .src-card .btn{margin:2px 6px 2px 0;}
body.theme-dark{--p1:#f07bff;--p2:#2ee6c5;--p3:#a78bfa;--p4:#ff7ad9;--p5:#5ec8ff;--cbg:rgba(255,255,255,.04);--seg:rgba(255,255,255,.06);--segtxt:#c9b6ee;}
body.theme-light{--p1:#a62bd6;--p2:#0f9f8a;--p3:#6a3df0;--p4:#d6249f;--p5:#1c7bd6;--cbg:rgba(255,255,255,.85);--seg:rgba(255,255,255,.75);--segtxt:#5d5688;}
.main-header{position:fixed!important;top:0;left:0;right:0;z-index:1030;}
.main-sidebar{position:fixed!important;top:0;bottom:0;left:0;height:100vh;min-height:0!important;padding-top:50px;z-index:1020;}
.main-sidebar .sidebar{height:calc(100vh - 50px);overflow-y:auto;overflow-x:hidden;padding-bottom:30px;}
.content-wrapper,.right-side{padding-top:50px;min-height:100vh;}
.main-sidebar .sidebar::-webkit-scrollbar{width:6px;} .main-sidebar .sidebar::-webkit-scrollbar-thumb{background:var(--border);border-radius:6px;}
.brand{display:flex;align-items:center;gap:14px;padding:18px 18px 14px;border-bottom:1px solid var(--border);margin-bottom:12px;}
.brand-logo{width:58px;height:58px;border-radius:50%;flex:0 0 58px;display:flex;align-items:center;justify-content:center;font-size:26px;color:#fff;background:radial-gradient(circle at 30% 25%,#7c4dff,#4a148c 70%);border:3px solid #2ee6c5;box-shadow:0 6px 18px rgba(124,77,255,.45);}
.brand .b1{font-size:19px;font-weight:800;letter-spacing:.3px;color:var(--text);line-height:1.1;} .brand .b2{font-size:12px;font-weight:700;letter-spacing:1.5px;color:var(--accent);margin-top:3px;} .brand .b3{font-size:10.5px;color:var(--muted);margin-top:3px;}
.ctl{padding:0 14px;margin-bottom:10px;} .ctl .form-group{margin:0 0 8px;}
.seg .shiny-options-group{display:flex;gap:4px;background:var(--seg);border:1.5px solid var(--border);border-radius:18px;padding:5px;}
.seg .radio-inline{flex:1;margin:0!important;padding:0!important;position:relative;}
.seg .radio-inline input{position:absolute;opacity:0;width:0;height:0;margin:0;}
.seg .radio-inline span{display:flex;align-items:center;justify-content:center;gap:6px;padding:8px 6px;border-radius:13px;font-weight:700;font-size:13px;cursor:pointer;color:var(--segtxt);transition:all .15s;}
.seg .radio-inline input:checked + span{background:linear-gradient(135deg,#4a148c,#e040fb);color:#fff;box-shadow:0 4px 12px rgba(224,64,251,.35);}
.flag{display:inline-block;width:22px;height:15px;border-radius:3px;background-size:cover;background-position:center;box-shadow:0 0 0 1px rgba(0,0,0,.18);}
.flag-id{background-image:url('data:image/svg+xml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHZpZXdCb3g9IjAgMCAzMCAyMCI+PHJlY3Qgd2lkdGg9IjMwIiBoZWlnaHQ9IjEwIiBmaWxsPSIjQ0UxMTI2Ii8+PHJlY3QgeT0iMTAiIHdpZHRoPSIzMCIgaGVpZ2h0PSIxMCIgZmlsbD0iI0ZGRkZGRiIvPjwvc3ZnPg==');} .flag-gb{background-image:url('data:image/svg+xml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHZpZXdCb3g9IjAgMCA2MCAzMCI+PGNsaXBQYXRoIGlkPSJzIj48cGF0aCBkPSJNMCwwIHYzMCBoNjAgdi0zMCB6Ii8+PC9jbGlwUGF0aD48Y2xpcFBhdGggaWQ9InQiPjxwYXRoIGQ9Ik0zMCwxNSBoMzAgdjE1IHogdjE1IGgtMzAgeiBoLTMwIHYtMTUgeiB2LTE1IGgzMCB6Ii8+PC9jbGlwUGF0aD48ZyBjbGlwLXBhdGg9InVybCgjcykiPjxwYXRoIGQ9Ik0wLDAgdjMwIGg2MCB2LTMwIHoiIGZpbGw9IiMwMTIxNjkiLz48cGF0aCBkPSJNMCwwIEw2MCwzMCBNNjAsMCBMMCwzMCIgc3Ryb2tlPSIjZmZmIiBzdHJva2Utd2lkdGg9IjYiLz48cGF0aCBkPSJNMCwwIEw2MCwzMCBNNjAsMCBMMCwzMCIgY2xpcC1wYXRoPSJ1cmwoI3QpIiBzdHJva2U9IiNDODEwMkUiIHN0cm9rZS13aWR0aD0iNCIvPjxwYXRoIGQ9Ik0zMCwwIHYzMCBNMCwxNSBoNjAiIHN0cm9rZT0iI2ZmZiIgc3Ryb2tlLXdpZHRoPSIxMCIvPjxwYXRoIGQ9Ik0zMCwwIHYzMCBNMCwxNSBoNjAiIHN0cm9rZT0iI0M4MTAyRSIgc3Ryb2tlLXdpZHRoPSI2Ii8+PC9nPjwvc3ZnPg==');}
.sidebar-menu>li{margin:0;} .sidebar-menu>li:nth-child(5n+1){--c:var(--p1);} .sidebar-menu>li:nth-child(5n+2){--c:var(--p2);} .sidebar-menu>li:nth-child(5n+3){--c:var(--p3);} .sidebar-menu>li:nth-child(5n+4){--c:var(--p4);} .sidebar-menu>li:nth-child(5n){--c:var(--p5);}
.sidebar-menu>li>a{display:flex;align-items:center;gap:10px;margin:6px 14px;padding:12px 14px;border-radius:16px;border:1.5px solid var(--c);background:var(--cbg);color:var(--c)!important;font-weight:700;font-size:13.5px;line-height:1.25;transition:all .15s;}
.sidebar-menu>li>a>.fa,.sidebar-menu>li>a>.fas,.sidebar-menu>li>a>svg{width:20px;text-align:center;flex:0 0 20px;}
.sidebar-menu>li>a:hover{transform:translateX(3px);background:var(--cbg)!important;color:var(--c)!important;filter:brightness(1.05);}
.sidebar-menu>li.active>a{background:linear-gradient(135deg,#4a148c,#e040fb)!important;color:#fff!important;border-color:rgba(255,255,255,.4);box-shadow:0 8px 20px rgba(224,64,251,.38);}
.sb-filters{margin:8px 14px 0;padding:10px 14px 4px;border:1.5px solid var(--border);border-radius:16px;background:var(--cbg);}
.nav-tabs{border-bottom:1px solid var(--border);} .nav-tabs>li>a{color:var(--muted)!important;border-radius:12px 12px 0 0;font-weight:700;border:1px solid transparent;background:transparent!important;} .nav-tabs>li.active>a{background:var(--panel)!important;color:var(--accent)!important;border:1px solid var(--border)!important;border-bottom-color:transparent!important;}
.tab-content{padding-top:8px;}
.main-header .logo{font-size:17px;}
.main-header .hdr-ctl{margin:7px 8px 0 0;} .main-header .hdr-ctl .form-group{margin:0;}
.main-header .hdr-ctl .shiny-options-group{padding:3px;border-radius:14px;gap:3px;}
.main-header .hdr-ctl .radio-inline span{padding:5px 13px;font-size:12px;border-radius:11px;}
.main-header .hdr-ctl .radio-inline{min-width:62px;}

/* ---- Revisi: tata letak, kartu, meta, interpretasi ---- */
.content{padding:18px 22px 28px;}
.content .row{margin-left:-8px;margin-right:-8px;margin-bottom:0;}
.content .row>[class*='col-']{padding-left:8px;padding-right:8px;}
.box{margin-bottom:16px;} .box-body{padding:12px 16px 14px;}
.kpi-grid{display:grid;grid-template-columns:repeat(5,minmax(0,1fr));gap:12px;margin-bottom:16px;}
.kpi-grid>.shiny-html-output{display:flex;min-width:0;}
.kpi-grid .kpi-card{flex:1;margin:0;min-height:158px;flex-direction:column;align-items:stretch;gap:8px;padding:14px 16px;}
.kpi-head{display:flex;align-items:center;gap:10px;}
.kpi-grid .kpi-icon{width:38px;height:38px;flex:0 0 38px;font-size:18px;border-radius:11px;}
.kpi-unit{font-size:12px;font-weight:600;color:var(--muted);margin-left:3px;}
.kpi-def{font-size:11px;color:var(--muted);line-height:1.4;}
.kpi-grid .kpi-scope{margin-top:auto;font-size:10.5px;line-height:1.35;}
@media (max-width:1500px){.kpi-grid{grid-template-columns:repeat(3,minmax(0,1fr));}}
@media (max-width:900px){.kpi-grid{grid-template-columns:repeat(2,minmax(0,1fr));}}
.viz-meta{display:flex;flex-wrap:wrap;gap:6px 14px;font-size:11px;color:var(--muted);margin:-2px 0 8px;}
.viz-meta span{white-space:nowrap;}
.viz-source{display:block;border-top:1px dashed var(--border);padding-top:6px;margin-top:8px;}
.viz-interp{font-size:13.5px;line-height:1.5;color:var(--text);background:rgba(160,80,240,.08);border-left:3px solid var(--accent);border-radius:0 10px 10px 0;padding:8px 12px;margin-top:10px;}
.viz-read{font-size:12.5px;line-height:1.5;color:var(--text);opacity:.85;background:rgba(46,230,197,.08);border-left:3px solid #2ee6c5;border-radius:0 10px 10px 0;padding:7px 12px;margin-top:10px;}
.method-list{margin:0;padding-left:18px;color:var(--text);font-size:13px;line-height:1.65;}
.method-list li{margin-bottom:4px;} .method-list b{color:var(--accent);}
.insight-box{margin-bottom:16px;}
.heat-guide{color:var(--muted);font-size:12.5px;margin:0 0 6px;} .heat-key{display:inline-block;width:11px;height:11px;border-radius:3px;vertical-align:middle;margin:0 4px 0 8px;}

/* ===== Revisi 2: sidebar bergrup, hero ilustrasi, kartu, latar ===== */
body.theme-light{--bg:#eceefd;--panel:#ffffff;--side:#fbfaff;--border:rgba(124,77,255,.14);--text:#2b2150;--muted:#6f6a96;--glow:0 10px 28px rgba(124,77,255,.10);--navtxt:#a3a9e6;--navhdr:#8f8ff0;--ic:#8b5cf6;--input:#ffffff;}
body.theme-dark{--navtxt:#b9a4dc;--navhdr:#c9a8ff;--ic:#c4a6ff;}
body.theme-light .content-wrapper,body.theme-light .right-side{background:radial-gradient(900px 420px at 88% -4%,rgba(167,139,250,.30),transparent 62%),radial-gradient(800px 480px at 4% 38%,rgba(110,220,205,.20),transparent 62%),radial-gradient(700px 500px at 70% 100%,rgba(196,181,253,.28),transparent 60%),linear-gradient(180deg,#f1f2ff 0%,#e7e8fb 100%)!important;}
.main-header .logo{display:flex!important;align-items:center;padding:0 14px!important;text-align:left;}
.hdr-brand{display:flex;align-items:center;gap:10px;line-height:1.15;} .hdr-brand .t1{font-size:19px;font-weight:800;color:var(--text);} .hdr-brand .t2{font-size:10px;font-weight:500;color:var(--muted);}
.main-sidebar .sidebar-menu>li>a{display:flex;align-items:center;gap:14px;margin:2px 12px;padding:12px 16px;border:none!important;border-radius:14px;background:transparent!important;color:var(--navtxt)!important;font-weight:600;font-size:14px;box-shadow:none;transform:none;filter:none;}
.main-sidebar .sidebar-menu>li>a>.fa,.main-sidebar .sidebar-menu>li>a>.fas,.main-sidebar .sidebar-menu>li>a>svg{color:#26b5a5!important;width:20px;flex:0 0 20px;text-align:center;font-size:16px;}
.main-sidebar .sidebar-menu>li>a:hover{background:rgba(139,92,246,.09)!important;transform:none;}
.main-sidebar .sidebar-menu>li.active>a{background:linear-gradient(90deg,#b79bf0 0%,#cdcff4 58%,#d2f0ec 100%)!important;color:#fff!important;border-left:4px solid #26b5a5!important;box-shadow:0 8px 20px rgba(139,92,246,.22);}
.main-sidebar .sidebar-menu>li.header{background:transparent!important;color:var(--navhdr)!important;font-size:12px;font-weight:800;letter-spacing:1.3px;padding:18px 26px 6px;text-transform:uppercase;}
.brand{border-bottom:none;padding:14px 18px 4px;margin-bottom:4px;} .brand-logo{background:none!important;border:none!important;box-shadow:none!important;width:64px;height:64px;flex:0 0 64px;}
.sb-illus{margin:16px 14px 0;border-radius:18px;overflow:hidden;box-shadow:0 6px 18px rgba(124,77,255,.14);} .sb-illus svg{width:100%;display:block;}
.sb-filters{border:none;background:rgba(139,92,246,.06);}
.hero{background:linear-gradient(100deg,#4b1fa8 0%,#6d35d6 45%,#7f4be0 100%);border-radius:22px;padding:24px 28px 16px;min-height:158px;box-shadow:0 14px 34px rgba(109,53,214,.30);margin-bottom:16px;}
.hero-bg-img{display:none;}
.hero-photo{background:url('hero.jpg') center/cover no-repeat;opacity:.95;}
.hero-photo::after{content:'';position:absolute;inset:0;background:linear-gradient(100deg,rgba(75,31,168,.55) 0%,rgba(109,53,214,.15) 60%,rgba(127,75,224,.05) 100%);}
.brand-logo img{width:100%;height:100%;border-radius:50%;object-fit:cover;border:3px solid #2ee6c5;box-shadow:0 6px 18px rgba(124,77,255,.35);}
.sb-illus img{width:100%;height:150px;object-fit:cover;display:block;}
.hero-art{position:absolute;right:0;top:0;bottom:0;width:60%;z-index:1;-webkit-mask-image:linear-gradient(90deg,transparent 0%,#000 40%);mask-image:linear-gradient(90deg,transparent 0%,#000 40%);} .hero-art svg{width:100%;height:100%;display:block;}
.hero-title{font-size:24px;font-weight:800;line-height:1.25;max-width:64%;} .hero-sub{font-size:14px;max-width:60%;margin-top:6px;opacity:.92;}
.hero-chips{display:flex;flex-wrap:wrap;gap:10px;margin-top:14px;max-width:70%;}
.hero-chip{display:inline-flex;align-items:center;gap:7px;padding:6px 14px;border-radius:999px;background:rgba(255,255,255,.16);border:1px solid rgba(255,255,255,.30);font-size:12px;}
.hero-auth{max-width:62%;margin-top:6px;font-size:11px;opacity:.9;} .hero-auth .chip{padding:2px 10px;font-size:11px;}
.eco-ic{display:inline-block;vertical-align:middle;}
.kpi-grid .kpi-card{background:var(--panel);border-radius:18px;box-shadow:var(--glow);}
.kpi-grid .kpi-icon{width:46px;height:46px;flex:0 0 46px;border-radius:14px;}
.insight-panel{overflow:hidden;border:1px solid var(--border);border-radius:18px;background:var(--panel);box-shadow:var(--glow);margin-bottom:16px;}
.insight-head{background:linear-gradient(90deg,#6d35d6,#8b4be8);color:#fff;padding:12px 16px;font-weight:700;font-size:15px;display:flex;align-items:center;gap:8px;} .insight-head svg{color:#fde68a;}
.insight-body{padding:14px 16px 16px;}
.insight-check{width:20px;height:20px;border-radius:50%;background:#22c55e;color:#fff;font-size:10px;display:flex;align-items:center;justify-content:center;flex:0 0 20px;margin-top:1px;}
.insight-rec{font-size:12.5px;line-height:1.5;color:var(--text);background:rgba(34,197,94,.10);border-radius:12px;padding:8px 12px;margin-top:4px;}
.eco-card{text-align:center;padding:16px;color:var(--ic);} .eco-card .cap{color:var(--muted);font-size:12.5px;line-height:1.5;margin-top:8px;} .eco-card .row-ic{display:flex;justify-content:center;gap:14px;margin-top:10px;}
.eco-strip{display:flex;justify-content:space-around;align-items:flex-start;flex-wrap:wrap;gap:14px;padding:8px 6px;}
.eco-item{display:flex;flex-direction:column;align-items:center;gap:6px;color:var(--muted);font-size:11px;font-weight:600;text-align:center;width:96px;} .eco-item svg{color:var(--ic);}
.bg-deco{position:fixed;top:50px;right:0;bottom:0;left:270px;pointer-events:none;z-index:0;overflow:hidden;} .bg-deco .d{position:absolute;color:var(--ic);opacity:.08;}
.sidebar-collapse .bg-deco{left:0;}
.content{position:relative;z-index:1;}
.trend-tools{display:flex;justify-content:flex-end;margin:-4px 0 6px;} .trend-tools .form-group{margin:0;}
.seg-sm .shiny-options-group{padding:3px;border-radius:14px;display:inline-flex;gap:3px;} .seg-sm .radio-inline{flex:0 0 auto;} .seg-sm .radio-inline span{padding:5px 16px;font-size:12px;border-radius:11px;}

/* ===== Revisi 3: tampilan baru (pencarian, hero foto, KPI 4 kolom, CTA) ===== */
.main-header,.main-header .navbar{overflow:visible!important;}
.main-header .navbar-custom-menu{float:none!important;display:flow-root;overflow:visible!important;}
.main-header .navbar-custom-menu>.navbar-nav{float:none!important;display:flex;align-items:flex-start;margin:0;padding-right:16px;}
.main-header .navbar-nav>li{float:none;}
.hdr-search{flex:1 1 auto;max-width:540px;margin:6px 12px 0 6px;}
.hdr-lang{margin-left:auto!important;}
.srch-wrap{position:relative;} .srch-wrap>.fa,.srch-wrap>.fas,.srch-wrap>svg{position:absolute;left:15px;top:11px;z-index:5;color:var(--muted);font-size:14px;pointer-events:none;}
.srch-wrap .form-group{margin:0;}
.srch-wrap .selectize-input{height:38px;border-radius:14px!important;padding:8px 14px 8px 40px!important;box-shadow:0 4px 14px rgba(124,77,255,.10)!important;font-size:13px;}
.srch-wrap .selectize-dropdown{z-index:3000!important;border-radius:12px;margin-top:4px;max-height:340px;box-shadow:0 12px 30px rgba(60,30,120,.18)!important;}
.srch-wrap .selectize-dropdown .optgroup-header{background:transparent!important;color:var(--navhdr)!important;font-weight:800;font-size:11px;letter-spacing:1px;text-transform:uppercase;}
.hero{min-height:200px;padding:28px 32px 18px;border-radius:22px;}
.hero-art{width:68%;}
.hero-photo::after{background:linear-gradient(100deg,rgba(75,31,168,.30) 0%,rgba(109,53,214,.05) 55%,rgba(0,0,0,.10) 100%);}
.hero-title{font-size:25px;max-width:62%;} .hero-sub{font-size:15px;margin-top:8px;}
.hero-tag{position:absolute;right:34px;bottom:22px;z-index:3;text-align:right;font-family:'Brush Script MT','Segoe Script','Lucida Handwriting',cursive;font-style:italic;font-size:22px;line-height:1.15;transform:rotate(-5deg);text-shadow:0 2px 10px rgba(0,0,0,.45);}
.sb-illus{position:relative;} .sb-tag{position:absolute;left:14px;right:14px;top:10px;font-family:'Brush Script MT','Segoe Script','Lucida Handwriting',cursive;font-style:italic;font-size:15px;line-height:1.2;color:#fff;text-shadow:0 1px 8px rgba(0,0,0,.55);}
.kpi-grid{grid-template-columns:repeat(4,minmax(0,1fr));}
@media (max-width:1500px){.kpi-grid{grid-template-columns:repeat(4,minmax(0,1fr));}}
@media (max-width:1000px){.kpi-grid{grid-template-columns:repeat(2,minmax(0,1fr));}}
.kpi-grid .kpi-card{min-height:130px;border:1px solid var(--border);}
.cta-card{position:relative;overflow:hidden;border-radius:18px;min-height:230px;padding:22px;color:#fff;margin-bottom:16px;display:flex;flex-direction:column;justify-content:center;box-shadow:0 14px 30px rgba(109,53,214,.28);background:linear-gradient(120deg,rgba(75,31,168,.93) 0%,rgba(109,53,214,.78) 60%,rgba(109,53,214,.45) 100%),url('sidebar.jpg') center/cover no-repeat;}
.cta-title{font-size:20px;font-weight:800;line-height:1.2;} .cta-sub{font-size:12.5px;opacity:.92;margin-top:8px;line-height:1.5;}
.cta-btn{display:inline-block;align-self:flex-start;margin-top:16px;background:#fff;color:#4b1fa8!important;font-weight:700;font-size:12.5px;padding:8px 16px;border-radius:999px;text-decoration:none!important;box-shadow:0 6px 16px rgba(0,0,0,.18);}
.sec-title{display:flex;align-items:center;gap:10px;font-size:15px;font-weight:800;color:var(--text);margin:8px 2px 12px;} .sec-title svg,.sec-title .fa,.sec-title .fas{color:#8b5cf6;}
/* ===== Revisi 4: gaya aplikasi wisata (krem, teal, kartu kaca) ===== */
body.theme-light{--bg:#f4f0e8;--panel:rgba(255,255,255,.88);--side:#fbf9f4;--border:rgba(31,111,106,.14);--text:#1f3a3a;--muted:#6b7f7c;--accent:#1f7a73;--accent2:#2a9d8f;--navtxt:#5f7774;--navhdr:#2a9d8f;--ic:#1f7a73;--glow:0 10px 28px rgba(31,90,86,.10);--input:#ffffff;--dotoff:rgba(31,111,106,.14);--cbg:rgba(255,255,255,.8);--seg:rgba(255,255,255,.85);--segtxt:#4f6a67;}
body.theme-light .content-wrapper,body.theme-light .right-side{background:radial-gradient(900px 460px at 90% -6%,rgba(42,157,143,.18),transparent 62%),radial-gradient(800px 480px at 0% 40%,rgba(125,200,190,.18),transparent 62%),linear-gradient(180deg,#f7f3ea 0%,#eef2ee 100%)!important;}
.greet{margin:2px 4px 14px;} .greet-h{font-size:30px;font-weight:700;color:var(--text);font-family:Georgia,'Times New Roman',serif;} .greet-s{font-size:14px;color:var(--muted);margin-top:2px;} .wave{display:inline-block;}
.hero-title,.cta-title,.box-title,.insight-head{font-family:Georgia,'Times New Roman',serif;}
body.theme-light .hero{background:rgba(255,255,255,.92);color:var(--text);border:1px solid var(--border);box-shadow:var(--glow);min-height:240px;padding:26px 30px;}
.hero .hero-photo{position:absolute;right:18px;top:18px;bottom:18px;width:38%;border-radius:22px;-webkit-mask-image:none;mask-image:none;box-shadow:0 12px 26px rgba(0,0,0,.20);opacity:1;}
.hero .hero-photo::after{display:none;}
.hero .hero-title{max-width:56%;font-size:27px;color:var(--text);} .hero .hero-sub{max-width:54%;color:var(--muted);opacity:1;} .hero .hero-chips{max-width:56%;}
body.theme-dark .hero .hero-title{color:#fff;} body.theme-dark .hero .hero-sub{color:rgba(255,255,255,.9);}
body.theme-light .hero-chip{background:rgba(42,157,143,.10);border-color:rgba(42,157,143,.25);color:var(--text);}
.hero-kicker{font-size:11px;font-weight:800;letter-spacing:1.6px;color:var(--accent2);margin-bottom:6px;}
.hero-cta{display:inline-block;margin-top:16px;background:linear-gradient(135deg,#2a9d8f,#1b655f);color:#fff!important;font-weight:700;font-size:13px;padding:9px 20px;border-radius:999px;text-decoration:none!important;box-shadow:0 8px 18px rgba(31,111,106,.30);}
.box{border-radius:22px!important;} .kpi-grid .kpi-card{border-radius:20px;}
.kpi-grid>.shiny-html-output:first-child .kpi-card{background:linear-gradient(135deg,#2a9d8f 0%,#1b655f 100%)!important;border:none;box-shadow:0 12px 26px rgba(31,111,106,.28);}
.kpi-grid>.shiny-html-output:first-child .kpi-card *{color:#fff!important;}
.kpi-grid>.shiny-html-output:first-child .kpi-icon{background:rgba(255,255,255,.18)!important;}
.qx-grid{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px;margin-bottom:16px;}
.qx-card{display:flex;flex-direction:column;gap:6px;padding:16px;border-radius:20px;background:var(--panel);border:1px solid var(--border);box-shadow:var(--glow);text-decoration:none!important;transition:transform .15s;}
.qx-card:hover{transform:translateY(-3px);}
.qx-ic{width:52px;height:52px;border-radius:16px;display:flex;align-items:center;justify-content:center;color:#fff;background:linear-gradient(135deg,#2a9d8f,#1b655f);}
.qx-t{font-weight:800;color:var(--text);font-size:14px;margin-top:4px;} .qx-s{font-size:12px;color:var(--muted);}
@media (max-width:1000px){.qx-grid{grid-template-columns:repeat(2,minmax(0,1fr));}}
body.theme-light .main-sidebar .sidebar-menu>li.active>a{background:linear-gradient(135deg,#2a9d8f,#1b655f)!important;color:#fff!important;border-left:none!important;box-shadow:0 8px 18px rgba(31,111,106,.30);}
body.theme-light .main-sidebar .sidebar-menu>li.active>a>.fa,body.theme-light .main-sidebar .sidebar-menu>li.active>a>.fas,body.theme-light .main-sidebar .sidebar-menu>li.active>a>svg{color:#fff!important;}
body.theme-light .main-sidebar .sidebar-menu>li>a:hover{background:rgba(42,157,143,.10)!important;}
body.theme-light .seg .radio-inline input:checked + span{background:linear-gradient(135deg,#2a9d8f,#1b655f);box-shadow:0 4px 12px rgba(31,111,106,.30);}
body.theme-light .btn-eco,body.theme-light .cta-btn{background:linear-gradient(135deg,#2a9d8f,#1b655f);}
body.theme-light .cta-btn{background:#fff;color:#1b655f!important;}
body.theme-light .insight-head{background:linear-gradient(90deg,#1b655f,#2a9d8f);}
body.theme-light .cta-card{background:linear-gradient(120deg,rgba(18,86,81,.93) 0%,rgba(31,111,106,.78) 60%,rgba(31,111,106,.45) 100%),url('sidebar.jpg') center/cover no-repeat;box-shadow:0 14px 30px rgba(31,111,106,.28);}
body.theme-light .nav-tabs>li.active>a{color:var(--accent)!important;}
body.theme-light .viz-interp{background:rgba(42,157,143,.08);} body.theme-light .opp-card,body.theme-light .auth-card,body.theme-light .art-card,body.theme-light .stat{background:rgba(42,157,143,.06);}
body.theme-light .sec-title svg,body.theme-light .sec-title .fa,body.theme-light .sec-title .fas{color:#2a9d8f;}
/* ===== Revisi 5: tampilan 3D (kaca melayang, kedalaman, miring) ===== */
body.theme-light .content-wrapper,body.theme-light .right-side{background:linear-gradient(180deg,rgba(244,240,232,.80) 0%,rgba(232,242,238,.88) 100%),url('hero.jpg') center/cover fixed no-repeat!important;}
body.theme-dark .content-wrapper,body.theme-dark .right-side{background:linear-gradient(180deg,rgba(18,7,31,.86),rgba(18,7,31,.92)),url('hero.jpg') center/cover fixed no-repeat!important;}
.content .row,.kpi-grid,.qx-grid{perspective:1600px;}
.main-header{box-shadow:0 10px 30px rgba(20,60,56,.12);}
.main-sidebar{top:62px!important;left:12px!important;bottom:12px!important;height:auto!important;padding-top:0!important;width:246px!important;border-radius:28px;border:1px solid rgba(255,255,255,.7)!important;background:rgba(255,255,255,.70)!important;-webkit-backdrop-filter:blur(18px) saturate(140%);backdrop-filter:blur(18px) saturate(140%);box-shadow:0 30px 60px rgba(20,60,56,.22),0 8px 18px rgba(20,60,56,.10),inset 0 1px 0 rgba(255,255,255,.9);overflow:hidden;}
body.theme-dark .main-sidebar{background:rgba(26,11,48,.72)!important;border:1px solid rgba(190,120,255,.30)!important;box-shadow:0 30px 60px rgba(0,0,0,.5),inset 0 1px 0 rgba(255,255,255,.08);}
.main-sidebar .sidebar{height:100%!important;}
.sidebar-collapse .main-sidebar{transform:translate(-290px,0)!important;}
.content-wrapper,.right-side{margin-left:270px!important;}
.sidebar-collapse .content-wrapper,.sidebar-collapse .right-side{margin-left:0!important;}
.box,.kpi-grid .kpi-card,.qx-card,.cta-card,.insight-panel,.hero{background-clip:padding-box;border:1px solid rgba(255,255,255,.75)!important;box-shadow:0 22px 44px rgba(20,60,56,.14),0 6px 14px rgba(20,60,56,.08),inset 0 1px 0 rgba(255,255,255,.95),inset 0 -2px 0 rgba(31,111,106,.05)!important;transition:transform .28s ease,box-shadow .28s ease;transform-style:preserve-3d;}
body.theme-light .box,body.theme-light .qx-card,body.theme-light .insight-panel,body.theme-light .kpi-grid .kpi-card{background:rgba(255,255,255,.72);-webkit-backdrop-filter:blur(14px) saturate(130%);backdrop-filter:blur(14px) saturate(130%);}
body.theme-light .hero{background:rgba(255,255,255,.80);-webkit-backdrop-filter:blur(16px);backdrop-filter:blur(16px);}
body.theme-dark .box,body.theme-dark .kpi-grid .kpi-card,body.theme-dark .qx-card,body.theme-dark .hero,body.theme-dark .insight-panel{border:1px solid rgba(190,120,255,.30)!important;box-shadow:0 22px 44px rgba(0,0,0,.45),inset 0 1px 0 rgba(255,255,255,.07)!important;}
.box:hover{transform:translateY(-4px);box-shadow:0 34px 60px rgba(20,60,56,.20),0 10px 20px rgba(20,60,56,.10),inset 0 1px 0 rgba(255,255,255,.95)!important;}
.kpi-grid .kpi-card:hover,.qx-card:hover{transform:translateY(-8px) rotateX(5deg) rotateY(-4deg) scale(1.02);box-shadow:0 40px 64px rgba(20,60,56,.26),0 12px 22px rgba(20,60,56,.12)!important;}
.kpi-grid .kpi-card .kpi-icon,.qx-ic{transform:translateZ(30px);box-shadow:0 12px 22px rgba(20,60,56,.22);}
.kpi-grid>.shiny-html-output:first-child .kpi-card{box-shadow:0 30px 52px rgba(27,101,95,.45),0 8px 16px rgba(27,101,95,.25),inset 0 1px 0 rgba(255,255,255,.35)!important;}
.hero{transform:perspective(1800px) rotateX(1.5deg);transform-origin:50% 100%;}
.hero .hero-photo{transform:perspective(1000px) rotateY(-9deg) rotateX(2deg) translateZ(40px);box-shadow:-18px 26px 40px rgba(20,60,56,.35),0 8px 16px rgba(20,60,56,.2);border:3px solid rgba(255,255,255,.85);}
.hero:hover .hero-photo{transform:perspective(1000px) rotateY(-3deg) rotateX(0deg) translateZ(55px);transition:transform .45s ease;}
.greet-h{text-shadow:0 3px 10px rgba(255,255,255,.7);}
.cta-card:hover{transform:translateY(-6px) rotateX(3deg);}
.opp-card,.auth-card,.art-card{box-shadow:0 14px 28px rgba(20,60,56,.10),inset 0 1px 0 rgba(255,255,255,.9);transition:transform .25s;} .opp-card:hover,.auth-card:hover,.art-card:hover{transform:translateY(-5px);}
.bg-deco .d{opacity:.10;filter:drop-shadow(0 18px 20px rgba(20,60,56,.25));}
.hero-cta,.cta-btn,.btn-eco{box-shadow:0 10px 18px rgba(27,101,95,.35),inset 0 1px 0 rgba(255,255,255,.4);} .hero-cta:hover,.btn-eco:hover{transform:translateY(-2px);}
@media (max-width:900px){.main-sidebar{width:230px!important;} .content-wrapper,.right-side{margin-left:0!important;} .hero .hero-photo{display:none;} .hero .hero-title,.hero .hero-sub,.hero .hero-chips{max-width:100%;}}

/* ---- Fitur Baru: Grade badges, roadmap, glosarium ---- */
.grade-badge{display:inline-flex;align-items:center;justify-content:center;width:48px;height:48px;border-radius:50%;font-size:24px;font-weight:900;border:3px solid currentColor;}
.sc-dim-card{border:1px solid var(--border);border-radius:16px;padding:14px;background:rgba(160,80,240,.07);transition:transform .2s;}
.sc-dim-card:hover{transform:translateY(-4px);}
.road-step{display:flex;gap:14px;align-items:flex-start;padding:12px 0;border-bottom:1px solid var(--border);}
.road-num{width:36px;height:36px;border-radius:50%;background:linear-gradient(135deg,#7c4dff,#e040fb);color:#fff;font-weight:800;display:flex;align-items:center;justify-content:center;flex:0 0 36px;font-size:15px;}
.road-body{flex:1;} .road-day{font-weight:700;color:var(--accent2);font-size:12.5px;} .road-act{color:var(--text);font-size:13px;line-height:1.5;margin-top:3px;}
.mag-kpi-row{display:flex;flex-wrap:wrap;gap:10px;margin-bottom:14px;}
.mag-kpi{flex:1 1 160px;border:1px solid var(--border);border-radius:14px;padding:12px 14px;background:rgba(160,80,240,.08);}
.mag-kpi .mv{font-size:21px;font-weight:800;color:var(--text);line-height:1.1;}
.mag-kpi .ml{font-size:11px;color:var(--muted);margin-top:3px;}
.glo-tbl{width:100%;border-collapse:collapse;} .glo-tbl th{color:var(--muted);font-size:11.5px;letter-spacing:.5px;text-transform:uppercase;padding:8px 12px;border-bottom:2px solid var(--border);}
.glo-tbl td{padding:10px 12px;border-bottom:1px solid var(--border);color:var(--text);font-size:13px;vertical-align:top;} .glo-tbl td:first-child{font-weight:700;white-space:nowrap;color:var(--accent);min-width:140px;}
.asean-bar .idn-highlight{filter:brightness(1.3);}
.cmp-country-col{flex:1;min-width:200px;border:1px solid var(--border);border-radius:16px;padding:14px;background:rgba(160,80,240,.07);}
.sim-scenario{display:grid;grid-template-columns:1fr 1fr;gap:12px;margin:10px 0;}
.insight-box .insight-item + .insight-item{margin-top:8px;}
.opp-num{font-size:14px!important;}

/* ---- Navigation & Clickable Improvements ---- */
.kpi-clickable{cursor:pointer;position:relative;}
.kpi-clickable:hover{cursor:pointer;}
.kpi-hint{font-size:11px;font-weight:700;color:var(--accent2);margin-top:6px;display:flex;align-items:center;gap:4px;opacity:.85;}
.kpi-clickable:hover .kpi-hint{opacity:1;text-decoration:underline;}

.calc-menu-bar{margin-bottom:18px;padding:10px 14px;background:rgba(42,157,143,.08);border-radius:18px;border:1.5px solid var(--border);}
.calc-menu-bar .shiny-options-group{display:flex;gap:10px;flex-wrap:wrap;}
.calc-menu-bar .radio-inline{margin:0!important;padding:0!important;cursor:pointer;}
.calc-menu-bar .radio-inline input{display:none;}
.calc-menu-bar .radio-inline span{display:inline-flex;align-items:center;gap:8px;padding:9px 18px;border-radius:12px;font-weight:700;font-size:13px;background:var(--panel);border:1.5px solid var(--border);color:var(--text);transition:all .2s ease;}
.calc-menu-bar .radio-inline input:checked + span{background:linear-gradient(135deg,#2a9d8f,#1b655f);color:#fff!important;border-color:transparent;box-shadow:0 6px 16px rgba(31,111,106,.35);transform:translateY(-2px);}

.opp-card-interactive{cursor:pointer;transition:transform .22s ease,box-shadow .22s ease,border-color .22s ease;position:relative;}
.opp-card-interactive:hover{transform:translateY(-6px);box-shadow:0 18px 36px rgba(20,60,56,.18)!important;}
.opp-card-interactive.active-opp{border:2px solid #2a9d8f!important;box-shadow:0 0 0 3px rgba(42,157,143,.25),0 18px 36px rgba(20,60,56,.18)!important;}
.btn-calc-jump{display:inline-flex;align-items:center;gap:6px;margin-top:12px;padding:6px 16px;border-radius:999px;background:rgba(42,157,143,.15);color:#1b655f;font-weight:700;font-size:12px;text-decoration:none!important;border:1px solid rgba(42,157,143,.25);transition:background .2s;}
.btn-calc-jump:hover{background:#2a9d8f;color:#fff!important;}
body.theme-dark .btn-calc-jump{background:rgba(190,120,255,.2);color:#d8b4fe;border-color:rgba(190,120,255,.3);}
body.theme-dark .btn-calc-jump:hover{background:#9b87f5;color:#fff!important;}

.sb-quick-title{font-size:11px;font-weight:700;letter-spacing:0.5px;color:var(--muted);margin-top:10px;margin-bottom:6px;text-transform:uppercase;}
.sb-quick-countries{display:flex;flex-wrap:wrap;gap:6px;margin-bottom:12px;}
.country-pill{padding:4px 9px;font-size:11px;font-weight:700;border-radius:8px;background:var(--panel);border:1px solid var(--border);color:var(--text);cursor:pointer;transition:all .15s ease;display:inline-flex;align-items:center;gap:4px;}
.country-pill:hover{background:rgba(42,157,143,.18);border-color:#2a9d8f;transform:translateY(-1px);}
.country-pill.active{background:linear-gradient(135deg,#2a9d8f,#1b655f);color:#fff!important;border-color:transparent;box-shadow:0 4px 10px rgba(31,111,106,.25);}

.hdr-search-container{display:flex;align-items:center;gap:8px;width:100%;}
.hdr-nav-dropdown-btn{position:relative;}
.btn-quick-nav{display:inline-flex;align-items:center;gap:6px;padding:8px 14px;border-radius:12px;font-size:12.5px;font-weight:700;background:linear-gradient(135deg,#2a9d8f,#1b655f);color:#fff;border:none;cursor:pointer;box-shadow:0 4px 12px rgba(31,111,106,.25);white-space:nowrap;transition:all .15s;}
.btn-quick-nav:hover{transform:translateY(-1px);box-shadow:0 6px 16px rgba(31,111,106,.35);}
.quick-nav-popup{position:absolute;top:calc(100% + 8px);left:0;z-index:9999;background:var(--panel);border:1.5px solid var(--border);border-radius:16px;box-shadow:0 20px 40px rgba(0,0,0,.25);padding:8px;width:240px;max-height:420px;overflow-y:auto;}
.quick-nav-item{display:flex;align-items:center;gap:10px;padding:8px 12px;border-radius:10px;color:var(--text);font-size:12.5px;font-weight:600;text-decoration:none!important;transition:background .15s;}
.quick-nav-item:hover{background:rgba(42,157,143,.15);color:var(--accent)!important;}
"

# ============================================================
# 4. UI  (struktur sama seperti contoh: dashboardPage -> header, sidebar, body)
# ============================================================
ui <- dashboardPage(
  skin = "purple", title = "NATURIX",
  dashboardHeader(
    title = tags$div(class = "hdr-brand", HTML(LEAF_SVG),
                     tags$div(tags$div(class = "t1", "NATURIX"), tags$div(class = "t2", "Environmental Impact Analytics"))),
    titleWidth = 270,
    tags$li(class = "dropdown hdr-search", uiOutput("search_ui")),
    tags$li(class = "dropdown hdr-ctl hdr-lang seg",
            radioButtons("lang", NULL, inline = TRUE, selected = "en", choiceValues = c("en", "id"),
                         choiceNames = list(tagList(span(class = "flag flag-gb"), "EN"), tagList(span(class = "flag flag-id"), "ID")))),
    tags$li(class = "dropdown hdr-ctl seg",
            radioButtons("theme", NULL, inline = TRUE, selected = "light", choiceValues = c("dark", "light"),
                         choiceNames = list(tagList(icon("moon"), "Dark"), tagList(icon("sun"), "Light"))))
  ),
  dashboardSidebar(
    width = 270,
    div(class = "brand",
        div(class = "brand-logo", tags$img(src = "globe.png", alt = "Globe")),
        div(div(class = "b1", "NATURIX"), div(class = "b2", "RESEARCH GROUP"), uiOutput("brand_sub", inline = TRUE))),
    sidebarMenuOutput("menu"),
    uiOutput("filters"),
    uiOutput("sb_art")
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML(APP_CSS)),
      tags$script(HTML("
        document.addEventListener('DOMContentLoaded',function(){document.body.classList.add('theme-light');});
        Shiny.addCustomMessageHandler('theme',function(m){
          document.body.classList.remove('theme-dark','theme-light');
          document.body.classList.add('theme-'+m);});
        document.addEventListener('click', function(e){
          var pop = document.getElementById('quickNavMenu');
          var btn = document.getElementById('quickNavToggle');
          if(pop && btn && !btn.contains(e.target) && !pop.contains(e.target)){
            pop.style.display = 'none';
          }
        });
        $(document).on('click', '.sidebar-menu a', function(e){
          var t = $(this).attr('data-value');
          if(t){
            Shiny.setInputValue('tabs', t, {priority: 'event'});
            Shiny.setInputValue('goto_tab', t, {priority: 'event'});
          }
        });"))
    ),
    div(class = "bg-deco",
        div(class = "d", style = "right:3%;top:6%;", eco_svg("globe", 230, sw = 1.4)),
        div(class = "d", style = "right:30%;bottom:4%;", eco_svg("sprout", 200, sw = 1.4)),
        div(class = "d", style = "left:2%;bottom:10%;", eco_svg("cycle", 170, sw = 1.4))),
    uiOutput("hero"),
    tabItems(
      tabItem("dash",    uiOutput("ui_dash")),
      tabItem("profile", uiOutput("ui_profile")),
      tabItem("carbon",  uiOutput("ui_carbon")),
      tabItem("waste",   uiOutput("ui_waste")),
      tabItem("drivers", uiOutput("ui_drivers")),
      tabItem("heat",    uiOutput("ui_heat")),
      tabItem("reg",     uiOutput("ui_reg")),
      tabItem("biz",     uiOutput("ui_biz")),
      tabItem("data",      uiOutput("ui_data")),
      tabItem("sources",   uiOutput("ui_sources_all")),
      tabItem("about",     uiOutput("ui_about")),
      tabItem("compare",   uiOutput("ui_compare")),
      tabItem("scorecard", uiOutput("ui_scorecard")),
      tabItem("simulator", uiOutput("ui_simulator")),
      tabItem("indonesia", uiOutput("ui_indonesia")),
      tabItem("glossary",  uiOutput("ui_glossary"))
    )
  )
)

# ============================================================
# 5. SERVER
# ============================================================
server <- function(input, output, session) {
  
  # ---------- bahasa, tema, filter ----------
  L    <- reactive(input$lang %||% "en")
  tt   <- function(k) { v <- TX[[k]]; if (is.null(v)) k else v[[L()]] }
  dark <- reactive(identical(input$theme, "dark"))
  observeEvent(input$theme, session$sendCustomMessage("theme", input$theme))
  
  fmt  <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE)
  vlab <- function(v) tt(REGV[[v]])
  
  filt    <- reactive({
    r <- input$region %||% "ALL"
    if (r == "ALL") W else W[W$region == r, ]
  })
  sel_iso <- reactive(input$country %||% "IDN")
  
  output$brand_sub <- renderUI(div(class = "b3", tt("brand_sub")))
  
  output$menu <- renderMenu({
    cur <- isolate(input$tabs) %||% "dash"
    mi <- function(id, key, ic) menuItem(tt(key), tabName = id, icon = icon(ic), selected = cur == id)
    hd <- function(txt) tags$li(class = "header", txt)
    sidebarMenu(id = "tabs",
                hd(lx("Menu Utama", "Main Menu")),
                mi("dash", "m_dash", "chart-pie"), mi("profile", "m_profile", "users"),
                hd(lx("Kajian Dampak Lingkungan", "Environmental Impact Studies")),
                mi("carbon", "m_carbon", "cloud"), mi("waste", "m_waste", "trash-can"), mi("drivers", "m_drivers", "gears"),
                hd(lx("Analisis & Modeling", "Analysis & Modeling")),
                mi("heat", "m_heat", "table-cells"), mi("reg", "m_reg", "chart-line"), mi("biz", "m_biz", "seedling"),
                hd(lx("Dokumentasi & Data", "Documentation & Data")),
                hd(lx("Fitur Lanjutan", "Advanced Features")),
                mi("compare",   "m_compare",   "code-compare"),
                mi("scorecard", "m_scorecard", "star"),
                mi("simulator", "m_simulator", "sliders"),
                mi("indonesia", "m_indonesia", "flag"),
                mi("glossary",  "m_glossary",  "book"),
                mi("data", "m_data", "download"), mi("sources", "m_sources_about", "circle-info"))
  })
  
  output$filters <- renderUI({
    cur_r <- isolate(input$region)  %||% "ALL"
    cur_c <- isolate(input$country) %||% "IDN"
    ch <- if (cur_r == "ALL") W[!is.na(W$msw_t_y), ] else W[!is.na(W$msw_t_y) & W$region == cur_r, ]
    ch <- ch[order(ch$country), ]
    if (!cur_c %in% ch$iso3 && nrow(ch) > 0) cur_c <- ch$iso3[1]
    
    quick_countries <- list(
      c("IDN", "\U0001F1EE\U0001F1E9 IDN"),
      c("THA", "\U0001F1F9\U0001F1ED THA"),
      c("JPN", "\U0001F1EF\U0001F1F5 JPN"),
      c("FRA", "\U0001F1EB\U0001F1F7 FRA"),
      c("USA", "\U0001F1FA\U0001F1F8 USA"),
      c("ESP", "\U0001F1EA\U0001F1F8 ESP"),
      c("CHN", "\U0001F1E8\U0001F1F3 CHN"),
      c("DEU", "\U0001F1E9\U0001F1EA DEU")
    )
    
    div(class = "sb-filters",
        h5(tt("filters")),
        selectInput("region", tt("region"),
                    choices = setNames(c("ALL", REGIONS), c(tt("all_regions"), REGIONS)), selected = cur_r),
        selectInput("country", tt("country"),
                    choices = setNames(ch$iso3, ch$country), selected = cur_c),
        div(class = "sb-quick-title", lx("Pilihan Cepat Negara:", "Quick Country Pick:")),
        div(class = "sb-quick-countries",
            lapply(quick_countries, function(cp) {
              is_active <- identical(cur_c, cp[1])
              tags$button(type = "button",
                          class = paste("country-pill", if (is_active) "active"),
                          onclick = sprintf("Shiny.setInputValue('select_country', '%s', {priority: 'event'});", cp[1]),
                          cp[2])
            }))
    )
  })
  
  observeEvent(input$select_country, {
    updateSelectInput(session, "country", selected = input$select_country)
    updateSelectInput(session, "sc_country", selected = input$select_country)
  })
  
  # ---------- helper bahasa & keterangan grafik ----------
  lx <- function(i, e) if (identical(L(), "en")) e else i
  scope_lbl <- reactive({
    r <- input$region %||% "ALL"
    if (r == "ALL") lx("Global (semua negara)", "Global (all countries)") else r
  })
  viz_src  <- function(...) div(class = "viz-source", icon("database"), " ", lx("Sumber: ", "Source: "), ...)
  viz_meta <- function(scope, period, unit)
    div(class = "viz-meta",
        span(icon("globe"), " ", lx("Cakupan: ", "Scope: "), scope),
        span(icon("calendar"), " ", lx("Periode: ", "Period: "), period),
        span(icon("ruler"), " ", lx("Satuan: ", "Unit: "), unit))
  interp <- function(...) div(class = "viz-interp", icon("lightbulb"), " ", strong(lx("Interpretasi: ", "Interpretation: ")), ...)
  read_tip <- function(...) div(class = "viz-read", icon("eye"), " ", strong(lx("Cara membaca: ", "How to read: ")), ...)
  explain  <- function(how, meaning) tagList(read_tip(how), interp(meaning))
  r_strength <- function(r) {
    a <- abs(r)
    if (a < .3) lx("lemah", "weak") else if (a < .6) lx("sedang", "moderate") else lx("kuat", "strong")
  }
  
  # ---------- navigasi antar-halaman (tombol & pencarian) ----------
  observeEvent(input$goto_tab, updateTabItems(session, "tabs", input$goto_tab), ignoreInit = TRUE)
  
  output$sb_art <- renderUI(div(class = "sb-illus", tags$img(src = "sidebar.jpg", alt = "Gunung Bromo"),
                                div(class = "sb-tag", lx("Pariwisata Berkelanjutan untuk Masa Depan Bumi", "Sustainable Tourism for the Planet's Future"))))
  
  output$search_ui <- renderUI({
    choices <- list(
      "Pages / Halaman" = c(
        "Dashboard \u00b7 Beranda Utama" = "t:dash",
        "Team Profile \u00b7 Profil Tim" = "t:profile",
        "Tourism Carbon Emissions \u00b7 Emisi Karbon Wisata" = "t:carbon",
        "Waste Generation \u00b7 Timbulan Sampah" = "t:waste",
        "Emission Drivers \u00b7 Faktor Pendorong" = "t:drivers",
        "Heat Map \u00b7 Korelasi Wilayah" = "t:heat",
        "Regression (OLS) \u00b7 Regresi" = "t:reg",
        "Business Opportunities \u00b7 Peluang Bisnis" = "t:biz",
        "Compare Countries \u00b7 Bandingkan Negara" = "t:compare",
        "Sustainability Scorecard \u00b7 Kartu Skor" = "t:scorecard",
        "What-If Simulator \u00b7 Simulator Dampak" = "t:simulator",
        "Indonesia in Focus \u00b7 Peringkat ASEAN" = "t:indonesia",
        "Technical Glossary \u00b7 Glosarium" = "t:glossary",
        "Data Explorer \u00b7 Unduh Data" = "t:data",
        "Sources & About \u00b7 Sumber & Tentang" = "t:sources"
      ),
      "Topics / Topik" = c(
        "Plastic waste \u00b7 Sampah plastik" = "t:waste#1",
        "Organic & food waste \u00b7 Sampah organik" = "t:waste#2",
        "Recycling rate \u00b7 Tingkat daur ulang" = "t:waste#3",
        "Aviation & transport CO2 \u00b7 Emisi penerbangan" = "t:carbon#1",
        "LMDI decomposition \u00b7 Dekomposisi emisi" = "t:drivers#1",
        "Correlation \u00b7 Hubungan antar variabel" = "t:heat#1",
        "Compost & plastic recycling business \u00b7 Usaha kompos & daur ulang" = "t:biz#1",
        "BSF Maggot Farming \u00b7 Budidaya Maggot BSF" = "t:biz#2",
        "Download CSV / Excel \u00b7 Unduh data" = "t:data#1",
        "Articles & references \u00b7 Artikel & pustaka" = "t:sources#1",
        "Authors \u00b7 Penyusun" = "t:profile#1"
      )
    )
    
    nav_items <- list(
      c("dash", "chart-pie", "Dashboard", "Dashboard"),
      c("carbon", "cloud", "Emisi Karbon Wisata", "Tourism Carbon"),
      c("waste", "trash-can", "Timbulan Sampah", "Waste Generation"),
      c("drivers", "gears", "Pendorong Emisi", "Emission Drivers"),
      c("heat", "table-cells", "Heat Map", "Heat Map"),
      c("reg", "chart-line", "Regresi OLS", "Regression"),
      c("biz", "seedling", "Peluang Bisnis", "Business Opportunities"),
      c("compare", "code-compare", "Bandingkan Negara", "Compare Countries"),
      c("scorecard", "star", "Kartu Skor", "Scorecard"),
      c("simulator", "sliders", "Simulator What-If", "What-If Simulator"),
      c("indonesia", "flag", "Indonesia ASEAN", "Indonesia in Focus"),
      c("glossary", "book", "Glosarium", "Glossary"),
      c("data", "download", "Data & Unduh", "Data Explorer"),
      c("profile", "users", "Profil Tim", "Team Profile"),
      c("sources", "circle-info", "Sumber & Tentang", "Sources & About")
    )
    
    div(class = "hdr-search-container",
        div(class = "hdr-nav-dropdown-btn",
            tags$button(type = "button", class = "btn-quick-nav", id = "quickNavToggle",
                        onclick = "var m=document.getElementById('quickNavMenu'); m.style.display=(m.style.display==='block'?'none':'block');",
                        icon("compass"), span(lx("Menu Cepat", "Quick Menu")), icon("chevron-down")),
            tags$div(id = "quickNavMenu", class = "quick-nav-popup", style = "display:none;",
                     lapply(nav_items, function(it) {
                       tags$a(href = "#", class = "quick-nav-item",
                              onclick = sprintf("Shiny.setInputValue('goto_tab','%s',{priority:'event'});document.getElementById('quickNavMenu').style.display='none';return false;", it[1]),
                              icon(it[2]), " ", lx(it[3], it[4]))
                     }))
        ),
        div(class = "srch-wrap", icon("magnifying-glass"),
            selectizeInput("gsearch", NULL, choices = choices, selected = NULL, width = "100%",
                           options = list(placeholder = lx("Cari halaman atau topik...", "Search page or topic..."),
                                          searchField = c("label", "value"), openOnFocus = TRUE, selectOnTab = TRUE, maxOptions = 300,
                                          dropdownParent = "body",
                                          onInitialize = I("function(){ this.setValue(''); }"))))
    )
  })
  observeEvent(input$gsearch, {
    v <- input$gsearch
    if (!is.null(v) && nzchar(v)) {
      if (startsWith(v, "t:")) updateTabItems(session, "tabs", sub("#.*$", "", sub("^t:", "", v)))
      updateSelectizeInput(session, "gsearch", selected = "")
    }
  }, ignoreInit = TRUE)
  
  output$hero <- renderUI({
    tl <- strsplit(tt("title"), ":\\s*")[[1]]
    tagList(
      div(class = "greet",
          div(class = "greet-h", lx("Halo, Penjelajah ", "Hello, Explorer "), span(class = "wave", "\U0001F44B")),
          div(class = "greet-s", lx("Siap menjelajahi dampak lingkungan pariwisata dunia?", "Ready to explore tourism's environmental impact worldwide?"))),
      div(class = "hero",
          div(class = "hero-art hero-photo"),
          div(class = "hero-content",
              div(class = "hero-kicker", lx("ANALISIS UTAMA", "FEATURED ANALYSIS")),
              div(class = "hero-title", tl[1]),
              div(class = "hero-sub", if (length(tl) > 1) tl[2] else tt("subtitle")),
              div(class = "hero-chips",
                  span(class = "hero-chip", icon("globe"), lx("Cakupan: ", "Scope: "), scope_lbl()),
                  span(class = "hero-chip", icon("calendar"), lx("Karbon 2009\u20132019; sampah 2022\u20132050", "Carbon 2009\u20132019; waste 2022\u20132050")),
                  span(class = "hero-chip", icon("database"), lx("Nature Communications 2024, World Bank 2026", "Nature Communications 2024, World Bank 2026"))),
              tags$a(href = "#", class = "hero-cta",
                     onclick = "Shiny.setInputValue('goto_tab','carbon',{priority:'event'});return false;",
                     lx("Mulai Jelajah", "Explore Now"), " \u2192"))))
  })
  
  # ---------- helper tema plotly ----------
  fcol <- reactive(if (dark()) "#f3eaff" else "#2b2150")
  gcol <- reactive(if (dark()) "rgba(255,255,255,.09)" else "rgba(80,60,160,.13)")
  thm_margin <- function(p) {
    mg <- list(); for (a in p$x$layoutAttrs) if (is.list(a$margin)) mg <- modifyList(mg, a$margin)
    modifyList(list(l = 50, r = 20, t = 20, b = 40), mg)
  }
  thm <- function(p, grid = TRUE) {
    p <- p %>% layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
                      font = list(color = fcol(), size = 12), legend = list(font = list(color = fcol())),
                      margin = thm_margin(p))
    if (grid) p <- p %>% layout(xaxis = list(gridcolor = gcol(), zerolinecolor = gcol()),
                                yaxis = list(gridcolor = gcol(), zerolinecolor = gcol()))
    p %>% config(displayModeBar = FALSE)
  }
  empty_plot <- function(msg) {
    plot_ly() %>% layout(annotations = list(list(text = msg, showarrow = FALSE, x = .5, y = .5,
                                                 xref = "paper", yref = "paper", font = list(color = fcol(), size = 13))),
                         xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)) %>% thm(FALSE)
  }
  
  # ---------- pembangun grafik (dipakai di beberapa tab) ----------
  gauge <- function(v, col) {
    if (!is.finite(v)) v <- 0
    off <- if (dark()) "rgba(255,255,255,.10)" else "rgba(124,77,255,.13)"
    plot_ly(labels = c("a", "b"), values = c(v, 100 - v), type = "pie", hole = .74, sort = FALSE,
            direction = "clockwise", textinfo = "none", hoverinfo = "skip", showlegend = FALSE,
            marker = list(colors = c(col, off), line = list(width = 0))) %>%
      layout(margin = list(l = 4, r = 4, t = 4, b = 4), paper_bgcolor = "rgba(0,0,0,0)",
             annotations = list(list(text = paste0(round(v), "%"), x = .5, y = .5, showarrow = FALSE,
                                     font = list(size = 22, color = fcol())))) %>%
      config(displayModeBar = FALSE)
  }
  
  mk_top <- function(src, n = 10) {
    d <- if (src == "RBA") RBA else DBA
    second <- if (src == "RBA") "outbound_mt" else "inbound_mt"
    d <- d[order(-d$total_mt), ]
    d <- d[seq_len(min(n, nrow(d))), ]
    d$country <- factor(d$country, levels = rev(d$country))
    plot_ly(y = d$country, x = d$domestic_mt, type = "bar", orientation = "h", name = tt("domestic"),
            marker = list(color = PAL$magenta)) %>%
      add_trace(x = d[[second]], name = if (src == "RBA") tt("outbound") else tt("inbound"),
                marker = list(color = PAL$cyan)) %>%
      layout(barmode = "stack", xaxis = list(title = list(text = "Mt CO2", font = list(size = 11))),
             yaxis = list(title = "", automargin = TRUE, tickfont = list(size = 11)),
             legend = list(orientation = "h", x = 0, y = -0.3, yanchor = "top", font = list(size = 10)),
             margin = list(l = 10, r = 15, t = 10, b = 100)) %>% thm()
  }
  
  mk_scatter <- function(metric) {
    d <- PC[!is.na(PC[[metric]]) & PC$region %in% unique(filt()$region), ]
    if (nrow(d) == 0) return(empty_plot("-"))
    p <- plot_ly(d, x = ~log10_gdp_cap, y = d[[metric]], color = ~region, colors = REGCOL,
                 type = "scatter", mode = "markers", text = ~country,
                 marker = list(size = 9, opacity = .85),
                 hovertemplate = "%{text}<br>log10 GDP/cap: %{x}<br>%{y} t/cap<extra></extra>")
    ds <- d[d$iso3 == sel_iso(), ]
    if (nrow(ds) > 0) {
      p <- p %>% add_trace(x = ds$log10_gdp_cap, y = ds[[metric]], inherit = FALSE, type = "scatter",
                           mode = "markers", text = ds$country, hoverinfo = "text", showlegend = FALSE,
                           marker = list(size = 22, color = "rgba(224,64,251,.30)",
                                         line = list(color = PAL$magenta, width = 2)))
    }
    p %>% layout(xaxis = list(title = list(text = tt("x_gdp"), font = list(size = 11))),
                 yaxis = list(title = list(text = tt("y_cf"), font = list(size = 11))),
                 legend = list(orientation = "h", x = 0, y = -0.4, yanchor = "top", font = list(size = 9), tracegroupgap = 0),
                 margin = list(l = 45, r = 15, t = 10, b = 150)) %>% thm()
  }
  
  mk_trend <- function(scope) {
    cc <- "#7c3aed"; wc <- "#14b8a6"
    yw <- c(2022, 2030, 2040, 2050)
    wcols <- c("msw_2022_t_y", "msw_2030_t_y", "msw_2040_t_y", "msw_2050_t_y")
    if (scope == "idn") {
      row <- W[W$iso3 == "IDN", ]
      wv <- as.numeric(row[1, wcols]) / 1e6
      rb <- RBA[RBA$iso3 %in% "IDN", ]
      cx <- if (nrow(rb)) 2019 else numeric(0); cy <- if (nrow(rb)) rb$total_mt[1] else numeric(0)
    } else {
      wv <- as.numeric(colSums(W[, wcols], na.rm = TRUE)) / 1e6
      cx <- c(2009, 2019); cy <- c(F09, F19)
    }
    p <- plot_ly()
    if (length(cx)) p <- p %>% add_trace(x = cx, y = cy, type = "scatter", mode = "lines+markers",
                                         name = lx("Emisi karbon wisata (Mt CO2, sumbu kiri)", "Tourism carbon (Mt CO2, left axis)"),
                                         line = list(color = cc, width = 3), marker = list(color = cc, size = 9),
                                         hovertemplate = "%{x}: %{y:,.1f} Mt CO2<extra></extra>")
    p <- p %>% add_trace(x = yw, y = wv, yaxis = "y2", type = "scatter", mode = "lines+markers",
                         name = lx("Timbulan sampah (Mt/tahun, sumbu kanan)", "Waste generation (Mt/year, right axis)"),
                         line = list(color = wc, width = 3), marker = list(color = wc, size = 9),
                         hovertemplate = "%{x}: %{y:,.1f} Mt/year<extra></extra>")
    ann <- list(list(x = 2050, y = wv[4], yref = "y2", text = fmt(wv[4], 0), showarrow = FALSE, xanchor = "left", xshift = 8,
                     bgcolor = wc, font = list(color = "#ffffff", size = 10), borderpad = 3))
    if (length(cx)) ann <- c(ann, list(list(x = cx[length(cx)], y = cy[length(cy)], text = fmt(cy[length(cy)], 0), showarrow = FALSE,
                                            xanchor = "left", xshift = 8, bgcolor = cc, font = list(color = "#ffffff", size = 10), borderpad = 3)))
    ymax <- max(c(cy, wv), na.rm = TRUE) * 1.15
    rg <- if (scope == "idn") NULL else c(0, ymax)
    p %>% layout(xaxis = list(title = lx("Tahun", "Year"), tickvals = c(2009, 2019, 2022, 2030, 2040, 2050), range = c(2007, 2054)),
                 yaxis = list(title = list(text = lx("Emisi karbon (Mt CO2)", "Carbon emissions (Mt CO2)"), font = list(size = 10, color = cc)),
                              rangemode = "tozero", range = rg, tickformat = ",.0f"),
                 yaxis2 = list(overlaying = "y", side = "right", rangemode = "tozero", range = rg, showgrid = FALSE,
                               title = list(text = lx("Sampah (Mt/tahun)", "Waste (Mt/year)"), font = list(size = 10, color = wc)), tickformat = ",.0f"),
                 showlegend = TRUE,
                 legend = list(orientation = "h", x = 0, y = 1.16, xanchor = "left", yanchor = "bottom", font = list(size = 10, color = fcol()), bgcolor = "rgba(0,0,0,0)"),
                 annotations = ann, margin = list(l = 60, r = 70, t = 50, b = 45)) %>% thm()
  }
  
  wrap_lab <- function(x, w = 12) vapply(x, function(z) paste(strwrap(z, w), collapse = "<br>"), "")
  
  heat_data <- function(cols, keys) {
    agg <- aggregate(W[cols], by = list(region = W$region), FUN = function(x) mean(x, na.rm = TRUE))
    z <- as.matrix(agg[cols]); z[is.nan(z)] <- NA
    ov <- vapply(cols, function(cn) mean(W[[cn]], na.rm = TRUE), 0)
    labs <- vapply(keys, tt, "")
    co <- order(-colMeans(z, na.rm = TRUE))
    z <- z[, co, drop = FALSE]; labs <- labs[co]; ov <- ov[co]
    ro <- order(-z[, 1], na.last = TRUE)
    list(z = z[ro, , drop = FALSE], x = labs, y = agg$region[ro], ov = unname(ov))
  }
  
  heat_plot <- function(h) {
    z <- h$z; zmax <- max(z, na.rm = TRUE)
    muted <- if (dark()) "#b9a4dc" else "#8a84a8"
    ann <- list(); k <- 0
    for (i in seq_len(nrow(z))) for (j in seq_len(ncol(z))) {
      v <- z[i, j]; k <- k + 1
      ann[[k]] <- list(x = h$x[j], y = h$y[i], xref = "x", yref = "y", showarrow = FALSE,
                       text = if (is.na(v)) "-" else if (v < 10) sprintf("%.1f", v) else sprintf("%.0f", v),
                       font = list(size = 12, color = if (is.na(v)) muted else if (v / zmax > .42) "#ffffff" else "#2b2150"))
    }
    plot_ly(x = h$x, y = h$y, z = z, type = "heatmap", xgap = 3, ygap = 3, zmin = 0, zmax = zmax,
            colorscale = HEAT_SEQ, hoverongaps = FALSE,
            colorbar = list(title = list(text = "%"), thickness = 12, len = .85),
            hovertemplate = "%{y}<br>%{x}: <b>%{z:.1f}%</b><extra></extra>") %>%
      layout(annotations = ann,
             xaxis = list(type = "category", side = "top", tickmode = "array", tickvals = h$x,
                          ticktext = wrap_lab(h$x, 11), tickangle = 0, showgrid = FALSE),
             yaxis = list(type = "category", autorange = "reversed", showgrid = FALSE, title = ""),
             margin = list(l = 150, t = 80, b = 10, r = 10)) %>% thm()
  }
  
  heat_insight <- function(h, lead_id, lead_en) {
    en <- identical(L(), "en")
    z <- h$z; n <- nrow(z)
    ok <- which(!is.na(z[, 1]))
    top <- ok[1]; low <- ok[length(ok)]
    if (en) sprintf("%s: %s (average %.0f%%). Highest region: %s (%.0f%%); lowest: %s (%.0f%%). Cells marked '-' have no data.",
                    lead_en, h$x[1], h$ov[1], h$y[top], z[top, 1], h$y[low], z[low, 1])
    else    sprintf("%s: %s (rata-rata %.0f%%). Wilayah tertinggi: %s (%.0f%%); terendah: %s (%.0f%%). Kotak bertanda '-' berarti data tidak tersedia.",
                    lead_id, h$x[1], h$ov[1], h$y[top], z[top, 1], h$y[low], z[low, 1])
  }
  
  # ---------- TAB: Dashboard ----------
  output$ui_dash <- renderUI({
    qcard <- function(tab, ic, t1, t2)
      tags$a(href = "#", class = "qx-card",
             onclick = sprintf("Shiny.setInputValue('goto_tab','%s',{priority:'event'});return false;", tab),
             div(class = "qx-ic", eco_svg(ic, 34, sw = 2)), div(class = "qx-t", t1), div(class = "qx-s", t2))
    tagList(
      div(class = "kpi-grid",
          uiOutput("kpi_carbon"), uiOutput("kpi_waste"), uiOutput("kpi_recycle"), uiOutput("kpi_collect")),
      div(class = "sec-title", icon("compass"), lx("Jelajah Cepat", "Quick Explore")),
      div(class = "qx-grid",
          qcard("carbon", "co2", tt("m_carbon"), lx("Emisi per negara & tren penerbangan", "Emissions by country & aviation trends")),
          qcard("waste", "bin", tt("m_waste"), lx("Komposisi & fasilitas pengolahan sampah", "Composition & waste treatment facilities")),
          qcard("drivers", "gears", tt("m_drivers"), lx("Dekomposisi pendorong kenaikan emisi", "LMDI decomposition of emission drivers")),
          qcard("biz", "sprout", tt("m_biz"), lx("Kalkulator 3 peluang bisnis berkelanjutan", "Calculator for 3 business opportunities")),
          qcard("compare", "code-compare", tt("m_compare"), lx("Komparasi langsung 2-3 negara pilihan", "Direct comparison of 2-3 chosen countries")),
          qcard("scorecard", "star", tt("m_scorecard"), lx("Kartu skor keberlanjutan & grade negara", "Sustainability scorecard & grades")),
          qcard("simulator", "sliders", tt("m_simulator"), lx("Simulasi skenario target interaktif", "Interactive target scenario simulator")),
          qcard("indonesia", "flag", tt("m_indonesia"), lx("Posisi Indonesia dalam peringkat ASEAN", "Indonesia's position in ASEAN rankings"))),
      fluidRow(
        box(width = 7, title = lx("Tren Emisi dan Timbulan Sampah", "Emission and Waste Trends"),
            div(class = "trend-tools seg seg-sm",
                radioButtons("trend_scope", NULL, inline = TRUE, selected = isolate(input$trend_scope) %||% "global",
                             choiceValues = c("global", "idn"), choiceNames = c("Global", "Indonesia"))),
            viz_meta(lx("Global / Indonesia", "Global / Indonesia"),
                     lx("karbon 2009\u20132019; sampah 2022\u20132050", "carbon 2009\u20132019; waste 2022\u20132050"),
                     lx("Mt CO2 (kiri); Mt sampah/tahun (kanan)", "Mt CO2 (left); Mt waste/year (right)")),
            plotlyOutput("p_trend", height = 300),
            read_tip(lx("Garis ungu = emisi karbon wisata (sumbu kiri), garis hijau = timbulan sampah (sumbu kanan). Tombol Global/Indonesia mengganti cakupan.",
                        "Purple line = tourism carbon (left axis), green line = waste generation (right axis). The Global/Indonesia switch changes the scope.")),
            uiOutput("int_trend"),
            viz_src("Nature Communications (2024); World Bank, What a Waste 3.0 (2026)")),
        box(width = 5, title = lx("Peta Sebaran Emisi Wisata", "Tourism Emission Map"),
            viz_meta(lx("Global (per negara)", "Global (by country)"), "2019", "Mt CO2 (RBA)"),
            plotlyOutput("p_map", height = 300),
            read_tip(lx("Makin pekat warna ungu, makin besar emisi wisata negara itu. Klik negara di peta untuk langsung memilihnya di seluruh dashboard.",
                        "The deeper the purple, the larger the emissions. Click any country on the map to immediately select it across the dashboard.")),
            uiOutput("int_map"),
            viz_src("Sun et al., Nature Communications 15:10384 (2024), Figure 1 (RBA)"))
      ),
      fluidRow(
        column(9, uiOutput("ui_insight")),
        column(3,
               div(class = "cta-card",
                   div(class = "cta-title", lx("Bersama Wujudkan Pariwisata Berkelanjutan", "Together Towards Sustainable Tourism")),
                   div(class = "cta-sub", lx("Data hari ini, untuk bumi yang lebih hijau esok hari.", "Data today, for a greener planet tomorrow.")),
                   tags$a(href = "#", class = "cta-btn",
                          onclick = "Shiny.setInputValue('goto_tab','carbon',{priority:'event'});return false;",
                          lx("Lihat Detail Analisis", "View Detailed Analysis"), " \u2192")))
      ),
      fluidRow(box(width = 12, title = lx("Metode Analisis", "Analysis Methods"), uiOutput("ui_methods")))
    )
  })
  
  
  output$ui_methods <- renderUI({
    tags$ul(class = "method-list",
            tags$li(HTML(lx("<b>Emisi karbon wisata (2009\u20132019):</b> estimasi jejak karbon 175 negara dengan model input-output berperluasan lingkungan (EEIO). RBA = emisi menurut negara asal wisatawan; DBA = menurut negara tujuan.",
                            "<b>Tourism carbon (2009\u20132019):</b> footprint of 175 countries from an environmentally extended input-output (EEIO) model. RBA = by tourists' country of residence; DBA = by destination."))),
            tags$li(HTML(lx("<b>Pendorong emisi:</b> dekomposisi LMDI memecah perubahan emisi menjadi teknologi, rantai pasok, pengeluaran, populasi, dan kendaraan pribadi.",
                            "<b>Emission drivers:</b> LMDI decomposition splits the change into technology, supply chain, expenditure, population and private vehicles."))),
            tags$li(HTML(lx("<b>Sampah (2022\u20132050):</b> data nasional World Bank. Komposisi dan pengolahan adalah rata-rata sederhana antarnegara (bukan rata-rata terbobot penduduk); daur ulang memakai median.",
                            "<b>Waste (2022\u20132050):</b> World Bank national data. Composition and treatment are simple cross-country averages (not population-weighted); recycling uses the median."))),
            tags$li(HTML(lx("<b>Hubungan antarvariabel:</b> korelasi Pearson dan regresi OLS lintas negara (tab Heat Map dan Regresi). Hasilnya menunjukkan asosiasi, bukan sebab-akibat.",
                            "<b>Relationships:</b> Pearson correlation and cross-country OLS regression (Heat Map and Regression tabs). Results show association, not causation."))),
            tags$li(HTML(lx("<b>Batasan:</b> semua data berskala negara; angka satu kawasan wisata memerlukan data lokal. Proyeksi dan skenario bersifat indikatif.",
                            "<b>Limitations:</b> all data are country-level; a specific destination needs local data. Projections and scenarios are indicative."))))
  })
  
  # ---------- KPI Cards individu (5 kartu) ----------
  mk_kpi_card <- function(ic, col, val, unit, lbl, change_txt, def_txt, scope_txt, target_tab = NULL) {
    div(class = paste("kpi-card", if (!is.null(target_tab)) "kpi-clickable"),
        title = paste0(def_txt, if (!is.null(target_tab)) lx(" (Klik untuk lihat detail halaman)", " (Click to open detailed page)")),
        onclick = if (!is.null(target_tab)) sprintf("Shiny.setInputValue('goto_tab','%s',{priority:'event'});", target_tab) else NULL,
        div(class = "kpi-head",
            div(class = "kpi-icon", style = paste0("color:", col, ";background:", col, "1f;"), eco_svg(ic, 32, sw = 2.2)),
            div(div(class = "kpi-val", val, span(class = "kpi-unit", unit)),
                div(class = "kpi-lbl", lbl))),
        if (!is.null(change_txt)) div(class = "kpi-change", change_txt),
        div(class = "kpi-def", def_txt),
        div(class = "kpi-scope", scope_txt),
        if (!is.null(target_tab)) div(class = "kpi-hint", lx("Buka Analisis Detail \u2192", "Open Detailed Analysis \u2192")))
  }
  
  output$kpi_carbon <- renderUI({
    mk_kpi_card("co2", "#7c3aed", fmt(F19), "Mt CO2", lx("Emisi Karbon Wisata Global", "Global Tourism Carbon"),
                sprintf("\u2191 %.1f%% (2009\u20132019)", FDIFF / F09 * 100),
                lx("Total emisi karbon seluruh aktivitas wisata dunia, basis RBA.", "Total carbon emissions of world tourism, RBA basis."),
                lx("Global | 2019 | tidak mengikuti filter | Nature Comms 2024", "Global | 2019 | not affected by filter | Nature Comms 2024"),
                target_tab = "carbon")
  })
  output$kpi_waste <- renderUI({
    d <- filt()
    mk_kpi_card("bin", "#16a34a", fmt(sum(d$msw_t_y, na.rm = TRUE) / 1e6, 1), lx("Mt/tahun", "Mt/year"),
                lx("Timbulan Sampah", "Waste Generation"),
                sprintf("%s %s | %.2f kg/%s/%s", nrow(d), lx("negara", "countries"), mean(d$msw_kg_cap_day, na.rm = TRUE), lx("kapita", "capita"), lx("hari", "day")),
                lx("Sampah padat perkotaan (MSW) per tahun; rata-rata per kapita adalah rata-rata sederhana antarnegara.", "Municipal solid waste (MSW) per year; per-capita value is a simple cross-country average."),
                paste0(scope_lbl(), " | 2022 | World Bank 2026"),
                target_tab = "waste")
  })
  output$kpi_recycle <- renderUI({
    v <- median(filt()$treat_recycling, na.rm = TRUE)
    mk_kpi_card("cycle", "#22a06b", sprintf("%.0f", v), lx("% sampah", "% of waste"), lx("Daur Ulang (median)", "Recycling (median)"), NULL,
                lx("Median persentase sampah yang didaur ulang di tiap negara.", "Median share of waste recycled across countries."),
                paste0(scope_lbl(), " | 2022 | World Bank 2026"),
                target_tab = "waste")
  })
  output$kpi_collect <- renderUI({
    v <- median(filt()$collect_total_waste, na.rm = TRUE)
    mk_kpi_card("hands", "#3b82f6", sprintf("%.0f", v), lx("% sampah", "% of waste"), lx("Cakupan Pengumpulan (median)", "Collection Coverage (median)"), NULL,
                lx("Median persentase sampah yang berhasil dikumpulkan.", "Median share of waste that is collected."),
                paste0(scope_lbl(), " | 2022 | World Bank 2026"),
                target_tab = "waste")
  })
  output$kpi_epr <- renderUI({
    d <- filt()
    mk_kpi_card("eco", "#0f9f8a", sprintf("%.0f", mean(d$epr_present %in% "Yes") * 100), lx("% negara", "% of countries"),
                lx("Negara dengan EPR", "Countries with EPR"),
                paste0(sum(d$epr_present %in% "Yes"), " ", lx("dari", "of"), " ", nrow(d)),
                lx("EPR = kebijakan tanggung jawab produsen yang diperluas.", "EPR = extended producer responsibility policy."),
                paste0(scope_lbl(), " | 2022 | World Bank 2026"),
                target_tab = "waste")
  })
  
  output$kpi_main <- renderUI({
    d <- filt()
    div(class = "kpi-body",
        div(class = "kpi-label", tt("k_carbon")),
        div(class = "kpi-big", paste0(fmt(F19), " Mt")),
        div(class = "kpi-row", span(tt("k_delta")),
            strong(sprintf("+%s Mt (+%.1f%%)", fmt(FDIFF), FDIFF / F09 * 100))),
        div(class = "kpi-row", span(tt("k_msw")),
            strong(paste0(fmt(sum(d$msw_t_y, na.rm = TRUE) / 1e6, 1), " Mt/", tt("yr")))),
        div(class = "kpi-row", span(tt("k_cap")),
            strong(sprintf("%.2f kg", mean(d$msw_kg_cap_day, na.rm = TRUE)))))
  })
  output$g_rec <- renderPlotly(gauge(median(filt()$treat_recycling, na.rm = TRUE), PAL$magenta))
  output$g_col <- renderPlotly(gauge(median(filt()$collect_total_waste, na.rm = TRUE), PAL$cyan))
  output$g_epr <- renderPlotly(gauge(mean(filt()$epr_present %in% "Yes") * 100, PAL$violet))
  
  output$dots <- renderUI({
    d <- filt()
    items <- list(c("comp_food", "c_food"), c("comp_paper", "c_paper"),
                  c("comp_plastic", "c_plastic"), c("comp_glass", "c_glass"))
    rows <- lapply(items, function(it) {
      p <- mean(d[[it[1]]], na.rm = TRUE); if (!is.finite(p)) p <- 0
      n <- min(10, round(p / 5))
      div(class = "dotrow", span(tt(it[2])),
          div(class = "dots", lapply(1:10, function(i) span(class = paste("dot", if (i <= n) "on" else "")))),
          strong(sprintf("%.0f%%", p)))
    })
    tagList(rows, div(class = "dotnote", tt("dot_note")))
  })
  
  
  comp_means <- reactive({
    d <- filt()
    v <- vapply(COMP_COLS, function(cn) mean(d[[cn]], na.rm = TRUE), 0)
    v[!is.finite(v)] <- 0
    v
  })
  
  # Peta sebaran emisi wisata (choropleth)
  output$p_map <- renderPlotly({
    d <- RBA[!is.na(RBA$iso3) & !is.na(RBA$total_mt) & RBA$total_mt > 0, ]
    if (nrow(d) == 0) return(empty_plot("-"))
    d$log_mt <- log10(d$total_mt)
    d$hover_txt <- paste0(d$country, "<br>", fmt(d$total_mt, 2), " Mt CO2")
    plot_ly(
      source = "p_map",
      key = d$iso3,
      type = "choropleth",
      locations = d$iso3,
      z = d$log_mt,
      text = d$hover_txt,
      hovertemplate = "%{text}<extra></extra>",
      colorscale = list(c(0,"#f2fcfa"), c(.3,"#8fe9d9"), c(.6,"#9b87f5"), c(1,"#d046f2")),
      zmin = min(d$log_mt, na.rm = TRUE),
      zmax = max(d$log_mt, na.rm = TRUE),
      colorbar = list(title = list(text = lx("Emisi (Mt CO2, skala log)", "Emissions (Mt CO2, log scale)"), font = list(size = 10, color = fcol())),
                      thickness = 10, len = 0.7, tickfont = list(color = fcol(), size = 9),
                      tickvals = log10(c(.1, 1, 10, 100, 1000))[log10(c(.1, 1, 10, 100, 1000)) >= min(d$log_mt) - .01 & log10(c(.1, 1, 10, 100, 1000)) <= max(d$log_mt) + .01],
                      ticktext = c("0,1", "1", "10", "100", "1.000")[log10(c(.1, 1, 10, 100, 1000)) >= min(d$log_mt) - .01 & log10(c(.1, 1, 10, 100, 1000)) <= max(d$log_mt) + .01]),
      marker = list(line = list(color = "rgba(0,0,0,0)", width = 0))
    ) %>%
      layout(
        geo = list(
          showframe = FALSE, showcoastlines = TRUE,
          coastlinecolor = "rgba(190,120,255,.4)",
          bgcolor = "rgba(0,0,0,0)",
          landcolor = if (dark()) "rgba(60,30,80,.4)" else "rgba(220,210,240,.5)",
          showlakes = FALSE,
          projection = list(type = "natural earth"),
          lataxis = list(range = c(-58, 85)),
          domain = list(x = c(0, 1), y = c(0, 1))
        ),
        paper_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 0, r = 0, t = 0, b = 0),
        font = list(color = fcol())
      ) %>%
      config(displayModeBar = FALSE)
  })

  observeEvent(event_data("plotly_click", source = "p_map"), {
    ed <- event_data("plotly_click", source = "p_map")
    if (!is.null(ed)) {
      clicked_iso <- ed$key
      if (is.null(clicked_iso) && !is.null(ed$pointNumber)) {
        d_map <- RBA[!is.na(RBA$iso3) & !is.na(RBA$total_mt) & RBA$total_mt > 0, ]
        if (ed$pointNumber + 1 <= nrow(d_map)) clicked_iso <- d_map$iso3[ed$pointNumber + 1]
      }
      if (!is.null(clicked_iso)) {
        updateSelectInput(session, "country", selected = clicked_iso)
        updateSelectInput(session, "sc_country", selected = clicked_iso)
      }
    }
  })
  
  # Insight Utama panel
  output$ui_insight <- renderUI({
    pct_change <- FDIFF / F09 * 100
    med_rec <- median(filt()$treat_recycling, na.rm = TRUE)
    cm <- comp_means(); labs <- vapply(COMP_KEYS, tt, ""); o <- order(-cm)
    rb <- RBA[!is.na(RBA$iso3) & !is.na(RBA$total_mt), ]
    top_country <- if (nrow(rb) > 0) rb$country[which.max(rb$total_mt)] else "-"
    insights <- list(
      sprintf(lx("Emisi karbon wisata global naik %.1f%% pada 2009\u20132019 (%s \u2192 %s Mt CO2).", "Global tourism carbon rose %.1f%% in 2009\u20132019 (%s \u2192 %s Mt CO2)."), pct_change, fmt(F09), fmt(F19)),
      sprintf(lx("%s adalah komponen sampah terbesar (%.0f%%); plastik menyumbang %.0f%%.", "%s is the largest waste component (%.0f%%); plastic accounts for %.0f%%."), labs[o[1]], cm[o[1]] / sum(cm) * 100, cm[3] / sum(cm) * 100),
      sprintf(lx("Daur ulang median hanya %.0f%% \u2014 peluang besar bagi ekonomi sirkular.", "Median recycling is only %.0f%% \u2014 a big circular-economy opportunity."), med_rec),
      sprintf(lx("%s adalah emitor wisata terbesar (basis RBA).", "%s is the largest tourism emitter (RBA basis)."), top_country))
    div(class = "insight-panel",
        div(class = "insight-head", eco_svg("bulb", 26, sw = 2.2), lx("Insight Utama", "Key Insights")),
        div(class = "insight-body",
            lapply(insights, function(txt) div(class = "insight-item", span(class = "insight-check", icon("check")), span(txt))),
            div(class = "insight-rec", strong(lx("Rekomendasi: ", "Recommendation: ")),
                lx("perkuat pengelolaan sampah organik dan plastik, serta dorong transportasi wisata rendah karbon di destinasi prioritas.",
                   "strengthen organic and plastic waste management and promote low-carbon tourism transport at priority destinations.")),
            div(style = "margin-top:12px;",
                tags$a(href = "#", class = "btn btn-eco btn-sm",
                       onclick = "Shiny.setInputValue('tabs','biz',{priority:'event'});return false;",
                       icon("chart-line"), " ", lx("Lihat Rekomendasi", "View Recommendations"), " ", icon("arrow-right")))))
  })
  
  # ---------- Interpretasi otomatis per grafik ----------
  int_sel_row <- reactive(W[W$iso3 == sel_iso(), ])
  output$int_map <- renderUI({
    d <- RBA[!is.na(RBA$iso3) & !is.na(RBA$total_mt), ]; d <- d[order(-d$total_mt), ][1:3, ]
    interp(sprintf(lx("Emisi terpusat di sedikit negara: %s (%s Mt), %s (%s Mt), dan %s (%s Mt). Warna memakai skala log, jadi selisih satu tingkat warna setara kelipatan 10.",
                      "Emissions are concentrated in a few countries: %s (%s Mt), %s (%s Mt) and %s (%s Mt). Colour uses a log scale, so one step equals a tenfold difference."),
                   d$country[1], fmt(d$total_mt[1], 0), d$country[2], fmt(d$total_mt[2], 0), d$country[3], fmt(d$total_mt[3], 0)))
  })
  
  output$p_trend   <- renderPlotly(mk_trend(input$trend_scope %||% "global"))
  output$int_trend <- renderUI({
    sc <- input$trend_scope %||% "global"
    wc <- c("msw_2022_t_y", "msw_2050_t_y")
    if (sc == "idn") {
      r <- W[W$iso3 == "IDN", ]; rb <- RBA[RBA$iso3 %in% "IDN", ]
      txt <- sprintf(lx("Sampah Indonesia diproyeksikan naik %.0f%% (2022\u20132050), dari %s ke %s Mt/tahun.%s",
                        "Indonesia's waste is projected to rise %.0f%% (2022\u20132050), from %s to %s Mt/year.%s"),
                     (r$msw_2050_t_y / r$msw_2022_t_y - 1) * 100, fmt(r$msw_2022_t_y / 1e6, 1), fmt(r$msw_2050_t_y / 1e6, 1),
                     if (nrow(rb)) sprintf(lx(" Emisi wisata (RBA, 2019): %s Mt CO2, sekitar %.1f%% dari total dunia. Hanya satu titik data karbon tersedia.",
                                              " Tourism emissions (RBA, 2019): %s Mt CO2, about %.1f%% of the world total. Only one carbon data point is available."),
                                           fmt(rb$total_mt[1], 1), rb$total_mt[1] / F19 * 100) else "")
    } else {
      t <- colSums(W[, wc], na.rm = TRUE)
      txt <- sprintf(lx("Emisi karbon wisata naik %.1f%% (2009\u20132019), sekitar %.1f%% per tahun. Sampah dunia diproyeksikan naik %.0f%% (2022\u20132050). Karbon hanya punya dua titik data (2009, 2019).",
                        "Tourism carbon rose %.1f%% (2009\u20132019), about %.1f%% a year. Global waste is projected to rise %.0f%% (2022\u20132050). Carbon has only two data points (2009, 2019)."),
                     FDIFF / F09 * 100, ((F19 / F09)^(1 / 10) - 1) * 100, (t[2] / t[1] - 1) * 100)
    }
    interp(txt)
  })
  
  # ---------- TAB: Karbon wisata ----------
  output$ui_carbon <- renderUI({
    tagList(
      fluidRow(
        box(width = 6, title = tt("top_title"),
            radioButtons("acc", tt("acc"), choices = setNames(c("RBA", "DBA"), c(tt("rba"), tt("dba"))),
                         selected = isolate(input$acc) %||% "RBA", inline = TRUE),
            viz_meta(lx("Global \u2014 20 negara teratas", "Global \u2014 top 20"), "2019", "Mt CO2"),
            plotlyOutput("c_top", height = 420),
            uiOutput("int_c_top"),
            viz_src("Nature Communications (2024), Figure 1 (RBA/DBA)")),
        box(width = 6, title = tt("scatter_title"),
            radioButtons("pcm", tt("metric"),
                         choices = setNames(c("cf_tcap", "cf_tcap_adj"), c(tt("v_cf"), tt("v_cfadj"))),
                         selected = isolate(input$pcm) %||% "cf_tcap", inline = TRUE),
            viz_meta(scope_lbl(), "2019", lx("t CO2/kapita vs log10 PDB per kapita", "t CO2/capita vs log10 GDP per capita")),
            plotlyOutput("c_scatter", height = 420),
            uiOutput("int_c_scatter"),
            viz_src("Nature Communications (2024), Figure 4"))
      ))
  })
  output$c_top     <- renderPlotly(mk_top(input$acc %||% "RBA", 20))
  output$c_scatter <- renderPlotly(mk_scatter(input$pcm %||% "cf_tcap"))
  
  output$int_c_top <- renderUI({
    src <- input$acc %||% "RBA"
    d <- if (src == "RBA") RBA else DBA
    d <- d[!is.na(d$total_mt) & d$total_mt > 0, ]; d <- d[order(-d$total_mt), ]
    if (nrow(d) < 3) return(NULL)
    tot <- sum(d$total_mt); top3 <- sum(d$total_mt[1:3]) / tot * 100; top20 <- sum(d$total_mt[1:min(20, nrow(d))]) / tot * 100
    dom <- d$domestic_mt[1] / d$total_mt[1] * 100
    how <- if (src == "RBA")
      lx("Satu batang = satu negara (Mt CO\u2082). Magenta = perjalanan domestik, hijau = perjalanan warganya ke luar negeri. RBA menghitung emisi menurut negara ASAL wisatawan.",
         "One bar = one country (Mt CO\u2082). Magenta = domestic trips, green = residents' trips abroad. RBA counts emissions by the tourists' ORIGIN country.")
    else
      lx("Satu batang = satu negara (Mt CO\u2082). Magenta = perjalanan domestik, hijau = kedatangan wisatawan asing. DBA menghitung emisi menurut negara TUJUAN wisata.",
         "One bar = one country (Mt CO\u2082). Magenta = domestic trips, green = inbound international tourists. DBA counts emissions by the DESTINATION country.")
    explain(how, sprintf(lx("%s di urutan teratas (%s Mt), dan %.0f%% emisinya berasal dari perjalanan domestik. Tiga negara teratas menyumbang %.0f%% dan 20 negara teratas %.0f%% dari total emisi wisata dunia. Artinya emisi wisata sangat terkonsentrasi di segelintir negara, sehingga kebijakan di negara-negara ini paling berdampak.",
                            "%s ranks first (%s Mt), and %.0f%% of its emissions come from domestic trips. The top 3 countries account for %.0f%% and the top 20 for %.0f%% of world tourism emissions. Emissions are highly concentrated, so policies in these countries matter most."),
                         d$country[1], fmt(d$total_mt[1], 0), dom, top3, top20))
  })
  
  output$int_c_scatter <- renderUI({
    m <- input$pcm %||% "cf_tcap"
    d <- PC[!is.na(PC[[m]]) & !is.na(PC$log10_gdp_cap) & PC$region %in% unique(filt()$region), ]
    if (nrow(d) < 5) return(NULL)
    r <- cor(d$log10_gdp_cap, d[[m]], use = "complete.obs")
    ds <- d[d$iso3 == sel_iso(), ]
    sel_txt <- if (nrow(ds) > 0) sprintf(lx(" %s: %.2f t/kapita, %s median negara lain (%.2f).", " %s: %.2f t/capita, %s the median of other countries (%.2f)."),
                                         ds$country[1], ds[[m]][1], if (ds[[m]][1] > median(d[[m]], na.rm = TRUE)) lx("di atas", "above") else lx("di bawah", "below"),
                                         median(d[[m]], na.rm = TRUE)) else ""
    how <- lx("Satu titik = satu negara. Sumbu X = PDB per kapita (skala log10; makin ke kanan makin kaya), sumbu Y = emisi wisata per kapita. Lingkaran besar = negara yang dipilih di sidebar.",
              "One dot = one country. X axis = GDP per capita (log10; further right = richer), Y axis = tourism emission per capita. The large ring = the country selected in the sidebar.")
    explain(how, paste0(sprintf(lx("Korelasi r = %.2f (%s, n = %d): negara yang lebih kaya cenderung punya emisi wisata per kapita %s. Ini asosiasi, bukan sebab-akibat.",
                                   "Correlation r = %.2f (%s, n = %d): richer countries tend to have %s tourism emissions per capita. This is association, not causation."),
                                r, r_strength(r), nrow(d), if (r > 0) lx("lebih tinggi", "higher") else lx("lebih rendah", "lower")), sel_txt))
  })
  
  # ---------- TAB: Sampah ----------
  output$ui_waste <- renderUI({
    tagList(
      fluidRow(
        box(width = 7, title = tt("w_top20"),
            viz_meta(scope_lbl(), "2022", lx("% berat (urut dari total sampah terbesar)", "% of weight (ranked by total waste)")),
            plotlyOutput("w_top20", height = 600), uiOutput("int_w_top20"), viz_src("World Bank, What a Waste 3.0 (2026)")),
        box(width = 5, title = tt("w_treat"), viz_meta(lx("Global per kelompok pendapatan", "Global by income group"), "2022", lx("% sampah", "% of waste")),
            plotlyOutput("w_treat", height = 600), uiOutput("int_w_treat"), viz_src("World Bank, What a Waste 3.0 (2026)"))
      ))
  })
  top20_data <- reactive({
    d <- filt()
    d <- d[!is.na(d$msw_t_y) & d$msw_t_y > 0 & !is.na(d$comp_food), ]
    d <- d[order(-d$msw_t_y), ]
    d[seq_len(min(20, nrow(d))), , drop = FALSE]
  })
  output$w_top20 <- renderPlotly({
    d <- top20_data()
    if (nrow(d) == 0) return(empty_plot("-"))
    lab <- paste0(d$country, " (", fmt(d$msw_t_y / 1e6, 1), " Mt)")
    cols <- c("#e040fb", "#9c27b0", "#7c4dff", "#4fc3f7", "#2ee6c5", "#ff4fd8", "#b0a4cc")
    p <- plot_ly()
    for (i in seq_along(COMP_COLS)) {
      v <- d[[COMP_COLS[i]]]; v[is.na(v)] <- 0
      p <- p %>% add_trace(x = v, y = lab, type = "bar", orientation = "h", name = tt(COMP_KEYS[i]),
                           marker = list(color = cols[i]),
                           hovertemplate = paste0("%{y}<br>", tt(COMP_KEYS[i]), ": %{x:.1f}%<extra></extra>"))
    }
    p %>% layout(barmode = "stack",
                 xaxis = list(title = "%", range = c(0, 105)),
                 yaxis = list(title = "", automargin = TRUE, tickfont = list(size = 11),
                              categoryorder = "array", categoryarray = rev(lab)),
                 legend = list(orientation = "h", x = 0, y = -0.1, yanchor = "top", font = list(size = 10)),
                 margin = list(l = 10, r = 15, t = 10, b = 80)) %>% thm()
  })
  output$w_treat <- renderPlotly({
    d <- W[!is.na(W$income_group) & W$income_group %in% c("LIC", "LMIC", "UMIC", "HIC"), ]
    agg <- aggregate(d[TREAT_COLS], by = list(g = d$income_group), FUN = function(x) mean(x, na.rm = TRUE))
    agg <- agg[match(c("LIC", "LMIC", "UMIC", "HIC"), agg$g), ]
    cols <- c("#e040fb", "#9c27b0", "#7c4dff", "#b388ff", "#2ee6c5", "#4fc3f7", "#ff4fd8", "#80deea")
    p <- plot_ly()
    for (i in seq_along(TREAT_COLS)) {
      y <- agg[[TREAT_COLS[i]]]; y[is.nan(y)] <- 0
      p <- p %>% add_trace(x = agg$g, y = y, type = "bar", name = tt(TREAT_KEYS[i]), marker = list(color = cols[i]))
    }
    p %>% layout(barmode = "stack", yaxis = list(title = "%"), xaxis = list(title = ""),
                 legend = list(orientation = "h", y = -0.25, font = list(size = 9))) %>% thm()
  })
  
  output$int_w_top20 <- renderUI({
    d <- top20_data()
    if (nrow(d) < 3) return(NULL)
    tot <- sum(filt()$msw_t_y, na.rm = TRUE)
    sh <- sum(d$msw_t_y) / tot * 100
    io <- which.max(d$comp_food); ip <- which.max(d$comp_plastic)
    explain(lx("Satu batang = satu negara, diurutkan dari penghasil sampah terbesar (paling atas). Panjang tiap warna = persen berat jenis sampah; angka dalam kurung = total sampah (juta ton/tahun). Total batang bisa sedikit di bawah atau di atas 100% karena pembulatan dan kelengkapan data sumber.",
               "One bar = one country, ranked from the largest waste generator (top). Length of each colour = % of weight by waste type; the number in brackets = total waste (million tonnes/year). A bar can sum slightly below or above 100% because of rounding and source data completeness."),
            sprintf(lx("%d negara teratas menghasilkan %.0f%% dari seluruh sampah pada cakupan terpilih (%s dari %s Mt/tahun). Porsi sampah makanan/organik tertinggi ada di %s (%.0f%%), sedangkan porsi plastik tertinggi ada di %s (%.0f%%). Rata-rata di 20 negara ini, organik %.0f%% dan plastik %.0f%%, sehingga pengolahan organik dan daur ulang plastik di negara-negara ini berdampak paling besar.",
                       "The top %d countries produce %.0f%% of all waste in the selected scope (%s of %s Mt/year). The highest food/organic share is in %s (%.0f%%), and the highest plastic share is in %s (%.0f%%). Across these 20 countries the average is %.0f%% organic and %.0f%% plastic, so organic treatment and plastic recycling in them would have the greatest impact."),
                    nrow(d), sh, fmt(sum(d$msw_t_y) / 1e6, 0), fmt(tot / 1e6, 0),
                    d$country[io], d$comp_food[io], d$country[ip], d$comp_plastic[ip],
                    mean(d$comp_food, na.rm = TRUE), mean(d$comp_plastic, na.rm = TRUE)))
  })
  
  output$int_w_treat <- renderUI({
    d <- W[!is.na(W$income_group) & W$income_group %in% c("LIC", "LMIC", "UMIC", "HIC"), ]
    agg <- aggregate(d[TREAT_COLS], by = list(g = d$income_group), FUN = function(x) mean(x, na.rm = TRUE))
    nz <- function(x) ifelse(is.finite(x), x, 0)
    get <- function(g) { r <- agg[agg$g == g, ]; if (nrow(r) == 0) return(NULL)
    list(bad = nz(r$treat_open_dump) + nz(r$treat_uncollected), good = nz(r$treat_compost) + nz(r$treat_recycling)) }
    lic <- get("LIC"); hic <- get("HIC")
    if (is.null(lic) || is.null(hic)) return(NULL)
    pola <- if (lic$bad > hic$bad) lx(" Pola ini menunjukkan makin tinggi pendapatan, makin sedikit sampah yang berakhir di tempat tak terkendali (asosiasi, bukan sebab-akibat).",
                                      " This suggests higher income goes with less waste ending up uncontrolled (association, not causation).") else ""
    explain(lx("Satu batang = satu kelompok pendapatan (LIC = rendah, LMIC = menengah bawah, UMIC = menengah atas, HIC = tinggi). Warna = cara sampah diolah; tinggi tiap warna = persentase sampah. Rata-rata sederhana antarnegara.",
               "One bar = one income group (LIC = low, LMIC = lower-middle, UMIC = upper-middle, HIC = high). Colour = treatment method; segment height = % of waste. Simple cross-country averages."),
            paste0(sprintf(lx("Di negara berpendapatan rendah (LIC), %.0f%% sampah berakhir di open dump atau tidak terkumpul, dibanding %.0f%% di negara berpendapatan tinggi (HIC). Daur ulang + kompos: %.0f%% di LIC vs %.0f%% di HIC.",
                              "In low-income countries (LIC), %.0f%% of waste ends in open dumps or is uncollected, versus %.0f%% in high-income countries (HIC). Recycling + compost: %.0f%% in LIC vs %.0f%% in HIC."),
                           lic$bad, hic$bad, lic$good, hic$good), pola))
  })
  
  # ---------- TAB: Pendorong emisi ----------
  output$ui_drivers <- renderUI({
    en <- identical(L(), "en")
    lmdi_note <- if (en)
      "Method: Log Mean Divisia Index (LMDI) decomposition. This technique decomposes the change in total tourism carbon emissions (2009\u20132019) into contributions from five additive factors: Technology (emission intensity per unit spend), Supply chain (input structure), Expenditure (tourist spending), Population (number of tourists), and Private vehicles (modal shift to cars). A positive value means that factor increased emissions; negative means it reduced them. Source: Sun et al. (2024), Nature Communications."
    else
      "Metode: Dekomposisi Log Mean Divisia Index (LMDI). Teknik ini mengurai perubahan total emisi karbon wisata (2009\u20132019) menjadi kontribusi dari lima faktor aditif: Teknologi (intensitas emisi per unit pengeluaran), Rantai pasok (struktur input), Pengeluaran (belanja wisatawan), Populasi (jumlah wisatawan), dan Kendaraan pribadi (pergeseran moda). Nilai positif berarti faktor tersebut menaikkan emisi; negatif berarti mengurangi. Sumber: Sun et al. (2024), Nature Communications."
    tagList(
      fluidRow(
        box(width = 12, title = if (en) "About the LMDI Method" else "Tentang Metode LMDI",
            div(class = "txt", p(lmdi_note)))
      ),
      fluidRow(
        box(width = 5, title = tt("wf_title"),
            plotlyOutput("d_wf", height = 400),
            uiOutput("int_d_wf"),
            div(class = "viz-source", if (en) "Source: Nature Comms 2024; LMDI decomposition" else "Sumber: Nature Comms 2024; Dekomposisi LMDI")),
        box(width = 7, title = tt("topdrv_title"),
            plotlyOutput("d_top", height = 400),
            uiOutput("int_d_top"),
            div(class = "viz-source", if (en) "Source: Nature Comms 2024; LMDI decomposition" else "Sumber: Nature Comms 2024; Dekomposisi LMDI"))))
  })
  output$d_wf <- renderPlotly({
    keys <- c("Technology", "Supply chain", "Expenditure", "Population", "Private vehicles")
    labs <- c(tt("d_tech"), tt("d_supply"), tt("d_exp"), tt("d_pop"), tt("d_veh"))
    vals <- as.numeric(GD[keys])
    o <- order(-vals)                       # kenaikan terbesar dulu, penurunan di akhir
    vals <- vals[o]; labs <- labs[o]
    bm <- if (identical(L(), "en")) "," else "."
    nf <- function(v) format(round(abs(v)), big.mark = bm, scientific = FALSE, trim = TRUE)
    xs <- c("2009", labs, "2019")
    xs <- factor(xs, levels = xs)
    txt <- c(nf(F09), ifelse(vals >= 0, paste0("+", nf(vals)), paste0("-", nf(vals))), nf(F19))
    tot_col <- if (dark()) "#6f8cff" else "#344d9a"
    cum <- cumsum(c(F09, vals))
    ymax <- max(c(F09, F19, cum), na.rm = TRUE) * 1.12
    plot_ly(type = "waterfall", x = xs,
            measure = c("absolute", rep("relative", length(vals)), "total"),
            y = c(F09, vals, F19),
            text = txt, textposition = "outside", textfont = list(size = 12, color = fcol()),
            cliponaxis = FALSE,
            hovertemplate = paste0("%{x}<br>%{text} Mt CO\u2082<extra></extra>"),
            increasing = list(marker = list(color = "#d946ef")),
            decreasing = list(marker = list(color = "#1abc9c")),
            totals = list(marker = list(color = tot_col)),
            connector = list(line = list(color = "#8a8aa3", width = 1.2, dash = "dash"))) %>%
      layout(yaxis = list(title = lx("Emisi (Mt CO\u2082)", "Emission (Mt CO\u2082)"), range = c(0, ymax), rangemode = "tozero",
                          separatethousands = TRUE),
             xaxis = list(title = "", automargin = TRUE),
             bargap = 0.45, showlegend = FALSE,
             margin = list(t = 28)) %>% thm()
  })
  output$d_top <- renderPlotly({
    d <- DEC2[order(-DEC2$total_kt), ][1:10, ]
    d$country <- factor(d$country, levels = d$country)
    cols <- c("technology", "supply_chain", "expenditure", "population", "private_vehicles")
    keys <- c("d_tech", "d_supply", "d_exp", "d_pop", "d_veh")
    pc <- c("#2ee6c5", "#4fc3f7", "#e040fb", "#7c4dff", "#ff4fd8")
    p <- plot_ly()
    for (i in seq_along(cols)) {
      p <- p %>% add_trace(x = d$country, y = d[[cols[i]]], type = "bar", name = tt(keys[i]), marker = list(color = pc[i]))
    }
    p %>% layout(barmode = "relative", yaxis = list(title = "kt"), xaxis = list(title = ""),
                 legend = list(orientation = "h", y = -0.2)) %>% thm()
  })
  
  output$int_d_wf <- renderUI({
    keys <- c("Technology", "Supply chain", "Expenditure", "Population", "Private vehicles")
    labs <- c(tt("d_tech"), tt("d_supply"), tt("d_exp"), tt("d_pop"), tt("d_veh"))
    vals <- as.numeric(GD[keys]); if (any(!is.finite(vals))) return(NULL)
    iu <- which.max(vals); id <- which.min(vals)
    brake <- if (vals[id] < 0) sprintf(lx(" Satu-satunya faktor yang menahan kenaikan adalah %s (%s Mt), tetapi belum cukup untuk mengimbangi faktor lain.",
                                          " The factor that held emissions back is %s (%s Mt), but not enough to offset the others."),
                                       labs[id], fmt(vals[id], 0)) else ""
    explain(lx("Batang pertama (2009) dan terakhir (2019) adalah total emisi. Batang di tengah = faktor yang menaikkan (magenta) atau menurunkan (hijau) emisi selama 10 tahun.",
               "The first (2009) and last (2019) bars are total emissions. Middle bars = factors that raised (magenta) or lowered (green) emissions over the 10 years."),
            paste0(sprintf(lx("Emisi wisata global naik dari %s Mt (2009) menjadi %s Mt (2019), tambahan %s Mt atau %.0f%%. Pendorong kenaikan terbesar: %s (+%s Mt).",
                              "Global tourism emissions rose from %s Mt (2009) to %s Mt (2019), an increase of %s Mt or %.0f%%. The biggest driver: %s (+%s Mt)."),
                           fmt(F09, 0), fmt(F19, 0), fmt(FDIFF, 0), FDIFF / F09 * 100, labs[iu], fmt(vals[iu], 0)), brake))
  })
  
  output$int_d_top <- renderUI({
    d <- DEC2[order(-DEC2$total_kt), ][1:10, ]
    cols <- c("technology", "supply_chain", "expenditure", "population", "private_vehicles")
    th <- c(tt("d_tech"), tt("d_supply"), tt("d_exp"), tt("d_pop"), tt("d_veh"))
    pos <- DEC2$total_kt[DEC2$total_kt > 0]
    sh3 <- sum(d$total_kt[1:3]) / sum(pos) * 100
    v1 <- as.numeric(d[1, cols]); i1 <- which.max(v1)
    explain(lx("Satu kolom = satu negara. Segmen di atas garis nol menaikkan emisi, segmen di bawahnya menurunkan; selisih bersihnya adalah perubahan emisi 2009\u20132019 (kt CO\u2082). Warna = jenis pendorong.",
               "One column = one country. Segments above zero raise emissions, those below lower them; the net result is the 2009\u20132019 change (kt CO\u2082). Colour = type of driver."),
            sprintf(lx("%s mengalami kenaikan emisi wisata terbesar (%s kt), terutama didorong oleh %s. Tiga negara teratas menyumbang sekitar %.0f%% dari seluruh kenaikan emisi dunia. Artinya pertumbuhan emisi wisata didominasi segelintir negara besar.",
                       "%s had the largest rise in tourism emissions (%s kt), mainly driven by %s. The top 3 countries account for about %.0f%% of all increases worldwide. Growth is dominated by a few large countries."),
                    d$country[1], fmt(d$total_kt[1], 0), th[i1], sh3))
  })
  
  # ---------- TAB: Heat map ----------
  output$ui_heat <- renderUI({
    tagList(
      fluidRow(
        box(width = 12, title = tt("heat_comp"),
            viz_meta(lx("Global per wilayah", "Global by region"), "2022", lx("% berat", "% of weight")),
            plotlyOutput("h_comp", height = 400),
            read_tip(lx("Baris = wilayah, kolom = jenis sampah. Makin pekat warna sebuah kotak, makin besar porsi jenis sampah itu di wilayah tersebut (angka = persen berat). Tanda '-' = data tidak tersedia.",
                        "Rows = regions, columns = waste types. The deeper a cell's colour, the larger that waste type's share in the region (number = % of weight). '-' = no data.")),
            interp(textOutput("h_comp_txt", inline = TRUE)),
            viz_src("World Bank, What a Waste 3.0 (2026)"))
      ),
      fluidRow(
        box(width = 12, title = tt("heat_corr"),
            viz_meta(scope_lbl(), lx("2019\u20132022", "2019\u20132022"), lx("koefisien korelasi r (\u22121 sampai 1)", "correlation coefficient r (\u22121 to 1)")),
            plotlyOutput("h_corr", height = 540),
            read_tip(lx("Setiap kotak = hubungan dua variabel. Angka mendekati +1 berarti keduanya naik bersama, mendekati \u22121 berarti berlawanan arah, dan mendekati 0 berarti hampir tidak berhubungan. Korelasi bukan sebab-akibat.",
                        "Each cell = the relationship between two variables. Near +1 = they rise together, near \u22121 = they move oppositely, near 0 = almost unrelated. Correlation is not causation.")),
            uiOutput("h_corr_txt"),
            viz_src("Nature Communications (2024); World Bank, What a Waste 3.0 (2026)"))
      )
    )
  })
  hc <- reactive(heat_data(COMP_COLS, COMP_KEYS))
  output$h_comp  <- renderPlotly(heat_plot(hc()))
  output$h_comp_txt  <- renderText(heat_insight(hc(), "Komponen terbesar", "Largest component"))
  
  corr_data <- reactive({
    vars <- c("msw_kg_cap_day", "gdp_per_cap", "comp_food", "comp_plastic", "treat_recycling",
              "treat_open_dump", "collect_total_waste", "cf_tcap", "cf_tcap_adj", "tourism_delta_kt")
    cm <- suppressWarnings(cor(filt()[, vars], use = "pairwise.complete.obs"))
    list(cm = cm, vars = vars)
  })
  output$h_corr <- renderPlotly({
    cd <- corr_data(); cm <- cd$cm; n <- length(cd$vars)
    labs <- vapply(cd$vars, vlab, "")
    z <- cm[2:n, 1:(n - 1), drop = FALSE]; z[upper.tri(z)] <- NA
    xl <- labs[1:(n - 1)]; yl <- labs[2:n]
    ann <- list(); k <- 0
    for (i in seq_len(nrow(z))) for (j in seq_len(ncol(z))) {
      v <- z[i, j]
      if (is.na(v)) next
      k <- k + 1
      ann[[k]] <- list(x = xl[j], y = yl[i], xref = "x", yref = "y", showarrow = FALSE, text = sprintf("%.2f", v),
                       font = list(size = 11.5, color = if (abs(v) > .6) "#ffffff" else "#2b2150"))
    }
    plot_ly(x = xl, y = yl, z = z, type = "heatmap", xgap = 3, ygap = 3, zmin = -1, zmax = 1,
            colorscale = HEAT_DIV, hoverongaps = FALSE,
            colorbar = list(title = list(text = "r"), thickness = 12, len = .85),
            hovertemplate = "%{y}<br>%{x}<br>r = <b>%{z:.2f}</b><extra></extra>") %>%
      layout(annotations = ann,
             xaxis = list(type = "category", tickmode = "array", tickvals = xl, ticktext = wrap_lab(xl, 14),
                          tickangle = 0, showgrid = FALSE),
             yaxis = list(type = "category", autorange = "reversed", tickmode = "array", tickvals = yl,
                          ticktext = wrap_lab(yl, 18), showgrid = FALSE),
             margin = list(l = 170, b = 120, t = 10, r = 10)) %>% thm()
  })
  output$h_corr_txt <- renderUI({
    cd <- corr_data(); cm <- cd$cm; n <- length(cd$vars); en <- identical(L(), "en")
    idx <- which(lower.tri(cm), arr.ind = TRUE)
    r <- cm[idx]; ok <- !is.na(r)
    idx <- idx[ok, , drop = FALSE]; r <- r[ok]
    o <- order(-abs(r))[seq_len(min(3, length(r)))]
    strength <- function(v) if (abs(v) < .3) (if (en) "weak" else "lemah") else if (abs(v) < .6) (if (en) "moderate" else "sedang") else (if (en) "strong" else "kuat")
    dirn <- function(v) if (v > 0) (if (en) "move together" else "naik bersama") else (if (en) "move oppositely" else "berlawanan arah")
    items <- lapply(o, function(k) {
      a <- vlab(cd$vars[idx[k, 1]]); b <- vlab(cd$vars[idx[k, 2]])
      tags$li(if (en) sprintf("'%s' and '%s': r = %.2f (%s, %s).", a, b, r[k], strength(r[k]), dirn(r[k]))
              else    sprintf("'%s' dan '%s': r = %.2f (%s, %s).", a, b, r[k], strength(r[k]), dirn(r[k])))
    })
    div(class = "txt", style = "margin-top:6px;",
        strong(if (en) "Strongest relationships:" else "Hubungan terkuat:"), tags$ul(items))
  })
  
  # ---------- TAB: Regresi ----------
  output$ui_reg <- renderUI({
    vch <- setNames(names(REGV), vapply(names(REGV), vlab, ""))
    en <- identical(L(), "en")
    ols_note <- if (en)
      "Method: Ordinary Least Squares (OLS) cross-country regression. OLS minimises the sum of squared residuals to estimate linear relationships between variables across countries. Results show associations (not causation). R-squared measures the proportion of variance explained. P-values test whether coefficients differ from zero. Use the log-transform option for right-skewed variables. All data are country-level (not destination-level)."
    else
      "Metode: Regresi Ordinary Least Squares (OLS) lintas negara. OLS meminimumkan jumlah kuadrat residu untuk mengestimasi hubungan linear antarvariabel di berbagai negara. Hasil menunjukkan asosiasi (bukan sebab-akibat). R-kuadrat mengukur proporsi variansi yang dijelaskan. P-value menguji apakah koefisien berbeda dari nol. Gunakan opsi transformasi log untuk variabel yang sangat miring ke kanan. Semua data berskala negara (bukan destinasi)."
    tagList(
      fluidRow(
        box(width = 12, title = if (en) "About OLS Regression Method" else "Tentang Metode Regresi OLS",
            div(class = "txt", p(ols_note)))
      ),
      fluidRow(
        box(width = 4, title = tt("m_reg"),
            selectInput("reg_y", tt("reg_y"), choices = vch, selected = isolate(input$reg_y) %||% "msw_kg_cap_day"),
            selectInput("reg_x", tt("reg_x"), choices = vch, multiple = TRUE,
                        selected = isolate(input$reg_x) %||% c("cf_tcap")),
            checkboxInput("reg_log", tt("reg_log"), value = isolate(input$reg_log) %||% FALSE),
            downloadButton("dl_reg", tt("reg_dl"), class = "btn-eco"),
            div(class = "note", tt("reg_note"))),
        box(width = 8, title = tt("reg_stats"), uiOutput("reg_stats"),
            h5(style = "margin-top:14px", tt("reg_interp")), uiOutput("reg_interp"))
      ),
      fluidRow(
        box(width = 6, title = tt("reg_plot"),
            selectInput("reg_c1", tt("ch_pick"), choices = chart_choices(), selected = isolate(input$reg_c1) %||% "scatter"),
            plotlyOutput("reg_plot1", height = 340), viz_src("Nature Communications (2024); World Bank (2026) \u2014 OLS")),
        box(width = 6, title = tt("reg_plot"),
            selectInput("reg_c2", tt("ch_pick"), choices = chart_choices(), selected = isolate(input$reg_c2) %||% "resid"),
            plotlyOutput("reg_plot2", height = 340), viz_src("Nature Communications (2024); World Bank (2026) \u2014 OLS"))
      ),
      fluidRow(box(width = 12, title = tt("reg_coef"), DTOutput("reg_coef"))),
      fluidRow(box(width = 12, title = tt("pred_title"), uiOutput("pred_inputs"), uiOutput("pred_out")))
    )
  })
  
  chart_choices <- function() {
    ks <- c("scatter", "bubble", "avf", "resid", "hist", "qq", "coef", "cook")
    setNames(ks, vapply(paste0("ch_", ks), tt, ""))
  }
  
  reg_fit <- reactive({
    y <- input$reg_y; xs <- setdiff(input$reg_x, y)
    validate(need(!is.null(y) && length(xs) > 0, tt("reg_need")))
    d <- filt()[, unique(c("country", y, xs)), drop = FALSE]
    d <- d[complete.cases(d), ]
    logged <- setNames(rep(FALSE, length(c(y, xs))), c(y, xs))
    if (isTRUE(input$reg_log)) for (v in c(y, xs)) if (nrow(d) > 0 && all(d[[v]] > 0)) { d[[v]] <- log(d[[v]]); logged[v] <- TRUE }
    validate(need(nrow(d) >= length(xs) + 5, tt("reg_n")))
    f <- as.formula(paste0("`", y, "` ~ ", paste0("`", xs, "`", collapse = " + ")))
    list(m = lm(f, data = d), d = d, y = y, xs = xs, logged = logged)
  })
  
  coef_df <- reactive({
    r <- reg_fit(); cs <- as.data.frame(coef(summary(r$m)))
    nm <- rownames(cs); nm <- gsub("`", "", nm)
    nm <- ifelse(nm == "(Intercept)", "(Intercept)", vapply(nm, function(z) if (z %in% names(REGV)) vlab(z) else z, ""))
    out <- data.frame(Variable = nm, Estimate = cs[, 1], Std.Error = cs[, 2], t = cs[, 3], p.value = cs[, 4],
                      Signif = cut(cs[, 4], c(-Inf, .001, .01, .05, .1, Inf), labels = c("***", "**", "*", ".", "")),
                      check.names = FALSE)
    out
  })
  
  output$reg_stats <- renderUI({
    r <- reg_fit(); s <- summary(r$m)
    pf_ <- pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE)
    card <- function(l, v) div(class = "stat", div(class = "v", v), div(class = "l", l))
    tagList(card(tt("r2"), sprintf("%.3f", s$r.squared)), card(tt("adjr2"), sprintf("%.3f", s$adj.r.squared)),
            card(tt("nobs"), nrow(r$d)),
            card(tt("pF"), if (pf_ < 0.001) "< 0.001" else sprintf("%.3f", pf_)))
  })
  
  output$reg_interp <- renderUI({
    r <- reg_fit(); s <- summary(r$m); cs <- coef(s)
    en <- identical(L(), "en")
    head <- if (en) sprintf("The model explains %.1f%% of the variation in '%s' across %d countries (R-squared = %.3f).",
                            s$r.squared * 100, vlab(r$y), nrow(r$d), s$r.squared)
    else    sprintf("Model menjelaskan %.1f%% variasi '%s' pada %d negara (R kuadrat = %.3f).",
                    s$r.squared * 100, vlab(r$y), nrow(r$d), s$r.squared)
    items <- lapply(r$xs, function(x) {
      key <- paste0("`", x, "`"); nm <- if (key %in% rownames(cs)) key else x
      b <- cs[nm, 1]; p <- cs[nm, 4]
      dir <- if (en) (if (b > 0) "positive" else "negative") else (if (b > 0) "positif" else "negatif")
      sig <- p < 0.05
      txt <- if (en) {
        if (sig) sprintf("'%s' has a significant %s association with Y (coefficient %.4g, p = %.3g).", vlab(x), dir, b, p)
        else sprintf("'%s' is not statistically significant at 5%% (coefficient %.4g, p = %.3g).", vlab(x), b, p)
      } else {
        if (sig) sprintf("'%s' berhubungan %s signifikan dengan Y (koefisien %.4g, p = %.3g).", vlab(x), dir, b, p)
        else sprintf("'%s' tidak signifikan pada taraf 5%% (koefisien %.4g, p = %.3g).", vlab(x), b, p)
      }
      tags$li(txt)
    })
    div(class = "txt", p(head), tags$ul(items))
  })
  
  reg_chart <- function(type) {
    r <- reg_fit(); m <- r$m; d <- r$d; en <- identical(L(), "en")
    fit <- unname(fitted(m)); res <- unname(resid(m))
    pt <- list(size = 9, color = PAL$magenta, opacity = .8, line = list(color = PAL$cyan, width = 1))
    lab_fit <- if (en) "Fitted" else "Nilai prediksi"
    lab_act <- if (en) "Actual" else "Nilai aktual"
    if (type == "scatter" && length(r$xs) > 1) type <- "avf"
    switch(type,
           scatter = {
             x <- d[[r$xs]]; o <- order(x)
             plot_ly() %>%
               add_trace(x = x, y = d[[r$y]], type = "scatter", mode = "markers", text = d$country, name = "Data", marker = pt,
                         hovertemplate = "%{text}<br>x=%{x:.3g}<br>y=%{y:.3g}<extra></extra>") %>%
               add_trace(x = x[o], y = fit[o], type = "scatter", mode = "lines", name = "OLS", line = list(color = PAL$cyan, width = 3)) %>%
               layout(xaxis = list(title = vlab(r$xs)), yaxis = list(title = vlab(r$y)), legend = list(orientation = "h", y = 1.1)) %>% thm()
           },
           bubble = {
             x <- d[[r$xs[1]]]
             idx <- match(d$country, W$country)
             reg <- W$region[idx]; pop <- W$population_2022[idx]; pop[is.na(pop)] <- median(pop, na.rm = TRUE)
             plot_ly(x = x, y = d[[r$y]], size = pop, color = reg, colors = REGCOL, text = d$country,
                     type = "scatter", mode = "markers", sizes = c(8, 50), marker = list(opacity = .7, line = list(width = 0)),
                     hovertemplate = "%{text}<br>x=%{x:.3g}<br>y=%{y:.3g}<extra></extra>") %>%
               layout(xaxis = list(title = vlab(r$xs[1])), yaxis = list(title = vlab(r$y)),
                      legend = list(orientation = "h", x = 0, y = -0.4, yanchor = "top", font = list(size = 9)),
                      margin = list(b = 150)) %>% thm()
           },
           avf = {
             plot_ly(x = fit, y = d[[r$y]], type = "scatter", mode = "markers", text = d$country, marker = pt,
                     hovertemplate = "%{text}<br>fit=%{x:.3g}<br>actual=%{y:.3g}<extra></extra>") %>%
               add_lines(x = range(fit), y = range(fit), inherit = FALSE, line = list(color = PAL$cyan, width = 3), showlegend = FALSE) %>%
               layout(xaxis = list(title = lab_fit), yaxis = list(title = lab_act)) %>% thm()
           },
           resid = {
             plot_ly(x = fit, y = res, type = "scatter", mode = "markers", text = d$country,
                     marker = list(size = 9, color = PAL$violet, opacity = .85, line = list(color = PAL$cyan, width = 1)),
                     hovertemplate = "%{text}<br>fit=%{x:.3g}<br>resid=%{y:.3g}<extra></extra>") %>%
               layout(xaxis = list(title = lab_fit), yaxis = list(title = "Residual"),
                      shapes = list(list(type = "line", x0 = min(fit), x1 = max(fit), y0 = 0, y1 = 0,
                                         line = list(color = PAL$magenta, dash = "dash")))) %>% thm()
           },
           hist = {
             plot_ly(x = res, type = "histogram", nbinsx = 20,
                     marker = list(color = PAL$violet, line = list(color = PAL$cyan, width = 1))) %>%
               layout(xaxis = list(title = "Residual"), yaxis = list(title = if (en) "Count" else "Frekuensi")) %>% thm()
           },
           qq = {
             z <- unname(rstandard(m)); qq <- qqnorm(z, plot.it = FALSE)
             q <- quantile(z, c(.25, .75), names = FALSE); tq <- qnorm(c(.25, .75))
             sl <- diff(q) / diff(tq); ic <- q[1] - sl * tq[1]
             plot_ly(x = qq$x, y = qq$y, type = "scatter", mode = "markers", text = d$country, marker = pt,
                     hovertemplate = "%{text}<extra></extra>") %>%
               add_lines(x = range(qq$x), y = ic + sl * range(qq$x), inherit = FALSE,
                         line = list(color = PAL$cyan, width = 3), showlegend = FALSE) %>%
               layout(xaxis = list(title = if (en) "Theoretical quantiles" else "Kuantil teoretis"),
                      yaxis = list(title = if (en) "Standardised residuals" else "Residual terstandar")) %>% thm()
           },
           coef = {
             cf <- coef(m)[-1]; nm <- gsub("`", "", names(cf))
             ci <- confint(m)[-1, , drop = FALSE]
             sdx <- vapply(nm, function(z) sd(d[[z]]), 0); sdy <- sd(d[[r$y]])
             b <- unname(cf * sdx / sdy); lo <- unname(ci[, 1] * sdx / sdy); hi <- unname(ci[, 2] * sdx / sdy)
             lab <- vapply(nm, vlab, "")
             plot_ly(y = lab, x = b, type = "bar", orientation = "h",
                     error_x = list(type = "data", symmetric = FALSE, array = hi - b, arrayminus = b - lo, color = fcol()),
                     marker = list(color = ifelse(b >= 0, PAL$magenta, PAL$cyan))) %>%
               layout(xaxis = list(title = if (en) "Standardised coefficient (95% CI)" else "Koefisien terstandar (95% CI)"),
                      yaxis = list(title = ""), margin = list(l = 200)) %>% thm()
           },
           cook = {
             cd <- unname(cooks.distance(m)); o <- order(-cd)[seq_len(min(15, length(cd)))]
             dd <- data.frame(country = d$country[o], cd = cd[o], stringsAsFactors = FALSE)
             dd$country <- factor(dd$country, levels = rev(dd$country))
             plot_ly(y = dd$country, x = dd$cd, type = "bar", orientation = "h", marker = list(color = PAL$violet)) %>%
               layout(xaxis = list(title = "Cook's distance"), yaxis = list(title = "")) %>% thm()
           })
  }
  output$reg_plot1 <- renderPlotly(reg_chart(input$reg_c1 %||% "scatter"))
  output$reg_plot2 <- renderPlotly(reg_chart(input$reg_c2 %||% "resid"))
  
  output$pred_inputs <- renderUI({
    r <- reg_fit()
    div(style = "display:flex;flex-wrap:wrap;gap:14px;",
        lapply(r$xs, function(x)
          div(style = "min-width:210px;",
              numericInput(paste0("pred_", x), vlab(x), value = signif(median(filt()[[x]], na.rm = TRUE), 4)))))
  })
  output$pred_out <- renderUI({
    r <- reg_fit()
    vals <- lapply(r$xs, function(x) {
      v <- input[[paste0("pred_", x)]]
      if (is.null(v) || is.na(v)) v <- median(filt()[[x]], na.rm = TRUE)
      if (isTRUE(r$logged[[x]])) log(max(v, 1e-9)) else v
    })
    nd <- as.data.frame(setNames(vals, r$xs), check.names = FALSE)
    pr <- tryCatch(predict(r$m, newdata = nd, interval = "prediction", level = .95), error = function(e) NULL)
    if (is.null(pr)) return(NULL)
    if (isTRUE(r$logged[[r$y]])) pr <- exp(pr)
    card <- function(l, v) div(class = "stat", div(class = "v", v), div(class = "l", l))
    tagList(div(class = "txt", strong(vlab(r$y))),
            card(tt("pred_fit"), signif(pr[1, "fit"], 4)),
            card(tt("pred_lwr"), signif(pr[1, "lwr"], 4)),
            card(tt("pred_upr"), signif(pr[1, "upr"], 4)))
  })
  output$reg_coef <- renderDT({
    datatable(coef_df(), rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>%
      formatSignif(c("Estimate", "Std.Error", "t", "p.value"), 4)
  })
  output$dl_reg <- downloadHandler(
    filename = function() "regression_coefficients.csv",
    content = function(file) write.csv(coef_df(), file, row.names = FALSE))
  
  # ---------- TAB: Peluang bisnis ----------
  output$ui_biz <- renderUI({
    fm <- mean(filt()$comp_food, na.rm = TRUE); pm <- mean(filt()$comp_plastic, na.rm = TRUE)
    en <- identical(L(), "en")
    ln <- function(i, e) if (en) e else i
    sec <- function(lbl, txt) p(strong(lbl), " ", txt)
    cur_choice <- input$biz_calc_choice %||% "maggot"
    
    two_cards <- div(class = "opp-grid opp-two",
                     div(class = paste("opp-card opp-card-interactive", if (cur_choice == "compost") "active-opp"),
                         onclick = "Shiny.setInputValue('biz_calc_choice','compost',{priority:'event'});var el=document.getElementById('biz_calc_box');if(el)el.scrollIntoView({behavior:'smooth'});return false;",
                         div(class = "opp-num", "1"),
                         if (cur_choice == "compost") span(class = "badge-ok", style = "float:right;", tt("calc_active_badge")),
                         h4(tt("bz1_t")),
                         sec(ln("Apa itu:", "What it is:"),
                             ln("Mengolah sisa makanan dari hotel, restoran, dan pasar menjadi kompos padat bernutrisi tinggi dan pupuk organik cair (POC).",
                                "Turning food scraps from hotels, restaurants and markets into high-nutrient solid compost and liquid bio-fertiliser (POC).")),
                         sec(ln("Mengapa masuk akal (data):", "Why it makes sense (data):"),
                             ln(sprintf("Sampah makanan rata-rata %.0f%% dari seluruh sampah, bagian terbesar. Di kawasan wisata jumlahnya besar dan mudah dipisahkan.", fm),
                                sprintf("Food waste averages %.0f%% of all waste, the largest share. In tourist areas it is plentiful and easy to separate.", fm))),
                         sec(ln("Cara memulai:", "How to start:"),
                             ln("Pisahkan sisa makanan di hotel dan restoran, siapkan mesin pencacah dan bak komposter aerob, lalu pasarkan ke petani & lanskap wisata.",
                                "Separate food scraps at hotels, set up an aerobic chopper and composter unit, then market to farms & resort landscaping.")),
                         sec(ln("Risiko:", "Risk:"),
                             ln("Bau, izin lingkungan, plastik yang tercampur, dan fluktuasi harga pasar.",
                                "Odour, permits, plastic contamination and market price swings.")),
                         tags$div(class = "btn-calc-jump", icon("calculator"), lx("Hitung di Kalkulator Kompos \u2193", "Calculate Compost Below \u2193"))),
                     div(class = paste("opp-card opp-card-interactive", if (cur_choice == "plastic") "active-opp"),
                         onclick = "Shiny.setInputValue('biz_calc_choice','plastic',{priority:'event'});var el=document.getElementById('biz_calc_box');if(el)el.scrollIntoView({behavior:'smooth'});return false;",
                         div(class = "opp-num", "2"),
                         if (cur_choice == "plastic") span(class = "badge-ok", style = "float:right;", tt("calc_active_badge")),
                         h4(tt("bz2_t")),
                         sec(ln("Apa itu:", "What it is:"),
                             ln("Mengumpulkan, memilah, mencacah, dan mengepres botol PET & kemasan plastik HDPE untuk dipasok ke industri daur ulang.",
                                "Collecting, sorting, crushing and baling PET bottles & HDPE plastics for supply to recycling mills.")),
                         sec(ln("Mengapa masuk akal (data):", "Why it makes sense (data):"),
                             ln(sprintf("Plastik sekitar %.0f%% dari sampah, dan daur ulang di banyak negara masih rendah. Botol wisatawan terkumpul di satu kawasan.", pm),
                                sprintf("Plastic is about %.0f%% of waste and recycling is still low in many countries. Tourist bottles pile up in one area.", pm))),
                         sec(ln("Cara memulai:", "How to start:"),
                             ln("Pasang titik drop-off di destinasi, gandeng bank sampah & hotel, beli mesin crusher/baling press, lalu jual ke pabrik daur ulang.",
                                "Install drop-off points, partner with waste banks & resorts, acquire crusher/baling press, then sell to plastic recyclers.")),
                         sec(ln("Risiko:", "Risk:"),
                             ln("Harga plastik daur ulang naik-turun dan biaya angkut mahal di pulau atau daerah terpencil.",
                                "Recycled-plastic prices swing and transport is costly on islands or remote areas.")),
                         tags$div(class = "btn-calc-jump", icon("calculator"), lx("Hitung di Kalkulator Plastik \u2193", "Calculate Plastic Below \u2193"))))
    # ---- Kartu #3: Maggot BSF ----
    food_pct <- mean(filt()$comp_food, na.rm = TRUE)
    org_ton  <- sum(filt()$msw_t_y * filt()$comp_food / 100, na.rm = TRUE)
    maggot_card <- div(class = paste("opp-card opp-card-interactive", if (cur_choice == "maggot") "active-opp"),
                       onclick = "Shiny.setInputValue('biz_calc_choice','maggot',{priority:'event'});var el=document.getElementById('biz_calc_box');if(el)el.scrollIntoView({behavior:'smooth'});return false;",
                       div(class = "opp-num", "3"),
                       if (cur_choice == "maggot") span(class = "badge-ok", style = "float:right;", tt("calc_active_badge")),
                       h4(tt("bz3_t")),
                       sec(tt("mag_what"),
                           ln("Mengolah sampah organik menggunakan larva Black Soldier Fly (BSF/Maggot) untuk menghasilkan maggot segar (pakan ternak/ikan), maggot kering (protein tinggi), dan kasgot (pupuk organik).",
                              "Using Black Soldier Fly (BSF) larvae to process organic waste into fresh larvae (animal/fish feed), dried larvae (high protein), and frass (organic fertiliser).")),
                       sec(tt("mag_why"),
                           ln(sprintf("Sampah organik rata-rata %.0f%% dari total MSW di wilayah ini. BSF dapat mereduksi 55-60%% berat sampah organik dalam 14 hari, menghasilkan protein bernilai tinggi dan pupuk organik.",
                                      food_pct),
                              sprintf("Organic waste averages %.0f%% of total MSW in this region. BSF can reduce 55-60%% of organic waste weight in 14 days, producing high-value protein and organic fertiliser.",
                                      food_pct))),
                       sec(tt("mag_how"),
                           ln("1) Siapkan kandang dan rak budidaya; 2) Dapatkan bibit BSF lokal atau beli telur; 3) Jalankan siklus 14-18 hari larva aktif; 4) Panen saat larva prepupa (hari ke-14-18); 5) Jual segar, keringkan, atau olah kasgot.",
                              "1) Set up housing and shelving; 2) Source local BSF colony or purchase eggs; 3) Run 14-18 day active larvae cycle; 4) Harvest at prepupae stage (day 14-18); 5) Sell fresh, dry for protein, or process frass.")),
                       sec(tt("mag_risk"),
                           ln("Bau dan lalat dewasa, izin lingkungan, plastik tercampur di sampah organik, fluktuasi harga pakan ternak, biosekuriti, dan cuaca ekstrem.",
                              "Odour and adult flies, environmental permits, plastic contamination in organic waste, animal-feed price volatility, biosecurity and extreme weather.")),
                       tags$div(class = "btn-calc-jump", icon("calculator"), lx("Hitung di Kalkulator Maggot \u2193", "Calculate Maggot Below \u2193")))
    
    tagList(
      fluidRow(box(width = 12, title = tt("biz_intro_t"),
                   div(class = "txt", p(tt("biz_intro_1")), p(class = "note", tt("biz_intro_2"))))),
      fluidRow(box(width = 12, title = tt("biz_two_t"),
                   div(class = "opp-grid opp-two", two_cards, maggot_card))),
      # ---- Kalkulator Terpadu 3-in-1 ----
      fluidRow(box(width = 12, id = "biz_calc_box", title = tt("biz_calc_title"),
                   div(class = "calc-menu-bar",
                       radioButtons("biz_calc_choice", tt("biz_calc_type"),
                                    choices = setNames(c("maggot", "compost", "plastic"),
                                                       c(paste("\U0001F41B", tt("opt_maggot")),
                                                         paste("\U0001F333", tt("opt_compost")),
                                                         paste("\u267B\uFE0F", tt("opt_plastic")))),
                                    selected = cur_choice, inline = TRUE)),
                   uiOutput("biz_calculator_ui")
      )),
      # ---- Tabel Komparasi ----
      fluidRow(box(width = 12, title = tt("mag_tbl_t"), uiOutput("mag_comp_tbl"))),
      # ---- Peta Jalan BSF ----
      fluidRow(box(width = 12, title = tt("mag_road"), uiOutput("mag_roadmap"))),
      fluidRow(
        box(width = 4, title = tt("biz_assump"),
            sliderInput("biz_org", tt("biz_org"), 5, 80, isolate(input$biz_org) %||% 30, step = 5),
            sliderInput("biz_plas", tt("biz_plas"), 5, 70, isolate(input$biz_plas) %||% 25, step = 5),
            numericInput("biz_pc", tt("biz_pc"), isolate(input$biz_pc) %||% 50, min = 0),
            numericInput("biz_pp", tt("biz_pp"), isolate(input$biz_pp) %||% 200, min = 0),
            div(class = "note", tt("biz_formula"))),
        box(width = 8, title = tt("biz_rank"), viz_meta(scope_lbl(), "2022", lx("indeks 0\u2013100", "index 0\u2013100")), plotlyOutput("biz_bar", height = 430), uiOutput("int_biz_bar"), viz_src("World Bank (2026); Nature Communications (2024) \u2014 indeks dihitung penyusun"))
      ),
      fluidRow(box(width = 12, title = tt("biz_sel"), uiOutput("biz_sel"))),
      fluidRow(
        box(width = 8, title = tt("pred_biz_t"),
            radioButtons("biz_scope", tt("biz_scope"),
                         choices = setNames(c("country", "filter"), c(tt("scope_c"), tt("scope_f"))),
                         selected = isolate(input$biz_scope) %||% "country", inline = TRUE),
            plotlyOutput("biz_pred_plot", height = 330), viz_src("World Bank (2026) \u2014 simulasi dari asumsi harga & tingkat tangkap")),
        box(width = 4, title = tt("pred_biz_tbl"), uiOutput("biz_pred_txt"))
      ),
      fluidRow(box(width = 12, title = tt("pred_biz_tbl"), DTOutput("biz_pred_tbl"))),
      fluidRow(
        box(width = 12, title = tt("biz_table"),
            downloadButton("dl_biz", tt("biz_dl"), class = "btn-eco"), DTOutput("biz_tbl"))
      )
    )
  })
  
  biz <- reactive({
    d <- filt(); d <- d[!is.na(d$msw_t_y) & d$msw_t_y > 0, ]
    fillmed <- function(x) ifelse(is.na(x), median(x, na.rm = TRUE), x)
    d$organic_t <- d$msw_t_y * fillmed(d$comp_food) / 100
    d$plastic_t <- d$msw_t_y * fillmed(d$comp_plastic) / 100
    gap <- 100 - fillmed(d$treat_recycling)
    tour <- fillmed(d$cf_tcap)
    pr <- function(x) { x[is.na(x)] <- median(x, na.rm = TRUE); percent_rank(x) * 100 }
    d$index <- round(.35 * pr(d$organic_t) + .25 * pr(d$plastic_t) + .20 * pr(gap) + .20 * pr(tour), 1)
    co <- (input$biz_org %||% 30) / 100; cp <- (input$biz_plas %||% 25) / 100
    d$rev_compost_m <- d$organic_t * co * (input$biz_pc %||% 50) / 1e6
    d$rev_plastic_m <- d$plastic_t * cp * (input$biz_pp %||% 200) / 1e6
    d
  })
  
  output$biz_bar <- renderPlotly({
    d <- biz(); d <- d[order(-d$index), ][1:min(15, nrow(d)), ]
    d$country <- factor(d$country, levels = rev(d$country))
    plot_ly(y = d$country, x = d$index, type = "bar", orientation = "h", text = d$region,
            source = "biz_bar", key = d$iso3,
            marker = list(color = d$index, colorscale = list(c(0, "#7c4dff"), c(.6, "#e040fb"), c(1, "#2ee6c5"))),
            hovertemplate = "%{y}<br>%{text}<br>%{x}<extra></extra>") %>%
      layout(xaxis = list(title = tt("biz_index"), range = c(0, 100)), yaxis = list(title = "")) %>% thm()
  })
  
  observeEvent(event_data("plotly_click", source = "biz_bar"), {
    ed <- event_data("plotly_click", source = "biz_bar")
    if (!is.null(ed)) {
      clicked_iso <- ed$key
      if (is.null(clicked_iso) && !is.null(ed$pointNumber)) {
        d_top <- biz(); d_top <- d_top[order(-d_top$index), ][1:min(15, nrow(d_top)), ]
        levels_ordered <- rev(d_top$country)
        pt_idx <- ed$pointNumber + 1
        if (pt_idx <= length(levels_ordered)) {
          c_name <- as.character(levels_ordered[pt_idx])
          clicked_iso <- d_top$iso3[d_top$country == c_name][1]
        }
      }
      if (!is.null(clicked_iso)) {
        updateSelectInput(session, "country", selected = clicked_iso)
        updateSelectInput(session, "sc_country", selected = clicked_iso)
      }
    }
  })
  
  output$int_biz_bar <- renderUI({
    d <- biz(); d <- d[order(-d$index), ]
    if (nrow(d) < 3) return(NULL)
    rk <- which(d$iso3 == sel_iso())
    sel <- if (length(rk) == 1) sprintf(lx(" Negara terpilih (%s) berada di peringkat %d dari %d.", " The selected country (%s) ranks %d of %d."), d$country[rk], rk, nrow(d)) else ""
    explain(lx("Indeks 0\u2013100 menggabungkan tonase sampah organik, tonase plastik, celah daur ulang, dan intensitas emisi wisata. Makin panjang batang, makin menarik negara itu sebagai lokasi usaha.",
               "The 0\u2013100 index combines organic tonnage, plastic tonnage, the recycling gap and tourism emission intensity. The longer the bar, the more attractive the country for a business."),
            paste0(sprintf(lx("Tiga teratas: %s (%.0f), %s (%.0f), dan %s (%.0f). Di %s, potensi pendapatan sekitar %s juta USD per tahun (kompos + plastik, sesuai asumsi di panel kiri). Indeks tinggi berarti volume sampah besar dan daur ulang masih rendah, bukan jaminan untung; cek asumsi harga dan biaya angkut.",
                              "Top three: %s (%.0f), %s (%.0f) and %s (%.0f). In %s, potential revenue is about %s million USD per year (compost + plastic, using the assumptions on the left). A high index means large waste volume and low recycling, not guaranteed profit; check price and transport-cost assumptions."),
                           d$country[1], d$index[1], d$country[2], d$index[2], d$country[3], d$index[3],
                           d$country[1], fmt(d$rev_compost_m[1] + d$rev_plastic_m[1], 1)), sel))
  })
  
  output$biz_sel <- renderUI({
    d <- biz(); row <- d[d$iso3 == sel_iso(), ]
    card <- function(l, v) div(class = "stat", div(class = "v", v), div(class = "l", l))
    if (nrow(row) == 0) return(div(class = "note", "-"))
    tagList(
      div(class = "txt", strong(row$country[1]), paste0(" - ", row$region[1])),
      card(tt("biz_index"), row$index[1]),
      card(tt("org_t"), fmt(row$organic_t[1])), card(tt("pla_t"), fmt(row$plastic_t[1])),
      card(tt("rev_c"), fmt(row$rev_compost_m[1], 2)), card(tt("rev_p"), fmt(row$rev_plastic_m[1], 2)))
  })
  
  proj_data <- reactive({
    scope <- input$biz_scope %||% "country"
    d <- if (scope == "country") W[W$iso3 == sel_iso(), ] else filt()
    validate(need(nrow(d) > 0, "-"))
    fm <- median(filt()$comp_food, na.rm = TRUE); pm <- median(filt()$comp_plastic, na.rm = TRUE)
    fo <- ifelse(is.na(d$comp_food), fm, d$comp_food) / 100
    fp <- ifelse(is.na(d$comp_plastic), pm, d$comp_plastic) / 100
    cols <- c("msw_2022_t_y", "msw_2030_t_y", "msw_2040_t_y", "msw_2050_t_y")
    org <- vapply(cols, function(cn) sum(d[[cn]] * fo, na.rm = TRUE), 0)
    pla <- vapply(cols, function(cn) sum(d[[cn]] * fp, na.rm = TRUE), 0)
    co <- (input$biz_org %||% 30) / 100; cp <- (input$biz_plas %||% 25) / 100
    pc <- input$biz_pc %||% 50; pp <- input$biz_pp %||% 200
    out <- data.frame(year = c(2022, 2030, 2040, 2050), organic_t = unname(org), plastic_t = unname(pla))
    scn <- c(cons = .5, base = 1, opt = 1.5)
    for (k in names(scn))
      out[[k]] <- unname((org * min(co * scn[[k]], 1) * pc + pla * min(cp * scn[[k]], 1) * pp) / 1e6)
    list(df = out, name = if (scope == "country") d$country[1] else paste0(tt("scope_f"), " (n = ", nrow(d), ")"))
  })
  
  output$biz_pred_plot <- renderPlotly({
    p <- proj_data(); df <- p$df
    plot_ly(df, x = ~year) %>%
      add_trace(y = ~cons, name = tt("scn_cons"), type = "scatter", mode = "lines+markers",
                line = list(color = PAL$cyan, width = 3, dash = "dot"), marker = list(color = PAL$cyan, size = 8)) %>%
      add_trace(y = ~base, name = tt("scn_base"), type = "scatter", mode = "lines+markers", fill = "tozeroy",
                fillcolor = "rgba(224,64,251,.18)", line = list(color = PAL$magenta, width = 4),
                marker = list(color = PAL$magenta, size = 9)) %>%
      add_trace(y = ~opt, name = tt("scn_opt"), type = "scatter", mode = "lines+markers",
                line = list(color = PAL$violet, width = 3, dash = "dash"), marker = list(color = PAL$violet, size = 8)) %>%
      layout(title = list(text = p$name, font = list(size = 12, color = fcol())),
             xaxis = list(title = "", tickvals = df$year), yaxis = list(title = tt("rev_unit")),
             legend = list(orientation = "h", y = -0.2), margin = list(t = 35)) %>% thm()
  })
  
  output$biz_pred_txt <- renderUI({
    p <- proj_data(); df <- p$df; en <- identical(L(), "en")
    b0 <- df$base[1]; b1 <- df$base[4]
    g <- if (is.finite(b0) && b0 > 0) (b1 / b0 - 1) * 100 else NA
    txt1 <- if (en) sprintf("Base scenario: potential revenue goes from %s M USD (2022) to %s M USD (2050)%s.",
                            fmt(b0, 2), fmt(b1, 2), if (is.na(g)) "" else sprintf(", a change of %+.0f%%", g))
    else     sprintf("Skenario dasar: potensi pendapatan dari %s juta USD (2022) menjadi %s juta USD (2050)%s.",
                     fmt(b0, 2), fmt(b1, 2), if (is.na(g)) "" else sprintf(", berubah %+.0f%%", g))
    txt2 <- if (en) "The change follows World Bank waste projections (population and income growth). Prices and capture rates are held constant (real terms)."
    else    "Perubahan mengikuti proyeksi sampah World Bank (pertumbuhan penduduk dan pendapatan). Harga dan tingkat tangkap dianggap tetap (nilai riil)."
    txt3 <- if (en) "This is a scenario simulation from your assumptions, not a certain forecast."
    else    "Ini simulasi skenario dari asumsi Anda, bukan ramalan pasti."
    div(class = "txt", p(strong(p$name)), p(txt1), p(txt2), p(class = "note", txt3))
  })
  
  output$biz_pred_tbl <- renderDT({
    df <- proj_data()$df
    out <- data.frame(df$year, round(df$organic_t), round(df$plastic_t), round(df$cons, 3), round(df$base, 3), round(df$opt, 3))
    names(out) <- c(tt("yr"), tt("org_t"), tt("pla_t"), paste(tt("scn_cons"), "(M USD)"),
                    paste(tt("scn_base"), "(M USD)"), paste(tt("scn_opt"), "(M USD)"))
    datatable(out, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) %>%
      formatRound(2:3, 0, mark = ",")
  })
  
  
  biz_out <- reactive({
    d <- biz()[order(-biz()$index), ]
    out <- data.frame(Country = d$country, Region = d$region, Index = d$index,
                      Organic_t = round(d$organic_t), Plastic_t = round(d$plastic_t),
                      Compost_Rev_MUSD = round(d$rev_compost_m, 3), Plastic_Rev_MUSD = round(d$rev_plastic_m, 3))
    names(out) <- c(tt("country"), tt("region"), tt("biz_index"), tt("org_t"), tt("pla_t"), tt("rev_c"), tt("rev_p"))
    out
  })
  output$biz_tbl <- renderDT(datatable(biz_out(), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_biz <- downloadHandler(filename = function() "business_opportunity.csv",
                                   content = function(file) write.csv(biz_out(), file, row.names = FALSE))
  
  # ---------- Kalkulator Terpadu 3-in-1 (Maggot, Kompos, Plastik) ----------
  output$biz_calculator_ui <- renderUI({
    choice <- input$biz_calc_choice %||% "maggot"
    if (choice == "maggot") {
      fluidRow(
        column(4,
               radioButtons("mag_mode", tt("mag_mode"),
                            choices = setNames(c("unit","country"), c(tt("mag_unit"), tt("mag_country"))),
                            selected = isolate(input$mag_mode) %||% "unit", inline = TRUE),
               conditionalPanel("input.mag_mode=='unit'",
                                numericInput("mag_input_kg", tt("mag_input"), value = isolate(input$mag_input_kg) %||% 100, min = 1, step = 10)),
               conditionalPanel("input.mag_mode=='country'",
                                sliderInput("mag_cap", tt("mag_capture"), 5, 60, isolate(input$mag_cap) %||% 20, step = 5)),
               sliderInput("mag_red",   tt("mag_red"),    30, 70, isolate(input$mag_red)   %||% 55, step = 5),
               sliderInput("mag_rf",    tt("mag_ratio_f"), 5, 35, isolate(input$mag_rf)    %||% 20, step = 1),
               sliderInput("mag_rk",    tt("mag_ratio_k"),10, 50, isolate(input$mag_rk)    %||% 30, step = 1),
               numericInput("mag_hf",   tt("mag_harga_f"), value = isolate(input$mag_hf)   %||% 5000,  min = 0, step = 500),
               numericInput("mag_hd",   tt("mag_harga_k"), value = isolate(input$mag_hd)   %||% 15000, min = 0, step = 500),
               numericInput("mag_hg",   tt("mag_harga_g"), value = isolate(input$mag_hg)   %||% 2000,  min = 0, step = 100),
               numericInput("mag_kurs", tt("mag_kurs"),    value = isolate(input$mag_kurs)  %||% 16000, min = 1),
               numericInput("mag_capex",tt("mag_capex_t"), value = isolate(input$mag_capex) %||% 17500000, min = 0, step = 500000),
               numericInput("mag_opex", tt("mag_opex_t"),  value = isolate(input$mag_opex)  %||% 3000000,  min = 0, step = 100000),
               div(class = "note", tt("mag_note"))
        ),
        column(8,
               uiOutput("mag_result"),
               br(),
               plotlyOutput("mag_sensitivity", height = 280),
               br(),
               uiOutput("mag_env_impact")
        )
      )
    } else if (choice == "compost") {
      fluidRow(
        column(4,
               radioButtons("cmp_mode", tt("mag_mode"),
                            choices = setNames(c("unit","country"), c(tt("mag_unit"), tt("mag_country"))),
                            selected = isolate(input$cmp_mode) %||% "unit", inline = TRUE),
               conditionalPanel("input.cmp_mode=='unit'",
                                numericInput("cmp_input_kg", tt("cmp_input_l"), value = isolate(input$cmp_input_kg) %||% 250, min = 1, step = 10)),
               conditionalPanel("input.cmp_mode=='country'",
                                sliderInput("cmp_cap", tt("cmp_cap_l"), 5, 60, isolate(input$cmp_cap) %||% 20, step = 5)),
               sliderInput("cmp_yield_s", tt("cmp_yield_s_l"), 15, 50, isolate(input$cmp_yield_s) %||% 30, step = 5),
               sliderInput("cmp_yield_l", tt("cmp_yield_l_l"), 2, 20, isolate(input$cmp_yield_l) %||% 5, step = 1),
               numericInput("cmp_price_s", tt("cmp_price_s_l"), value = isolate(input$cmp_price_s) %||% 1500, min = 100, step = 100),
               numericInput("cmp_price_l", tt("cmp_price_l_l"), value = isolate(input$cmp_price_l) %||% 10000, min = 1000, step = 1000),
               numericInput("cmp_capex", tt("cmp_capex_l"), value = isolate(input$cmp_capex) %||% 12000000, min = 0, step = 500000),
               numericInput("cmp_opex", tt("cmp_opex_l"), value = isolate(input$cmp_opex) %||% 2500000, min = 0, step = 100000),
               div(class = "note", tt("cmp_note"))
        ),
        column(8,
               uiOutput("cmp_result"),
               br(),
               plotlyOutput("cmp_sensitivity", height = 280),
               br(),
               uiOutput("cmp_env_impact")
        )
      )
    } else {
      fluidRow(
        column(4,
               radioButtons("pls_mode", tt("mag_mode"),
                            choices = setNames(c("unit","country"), c(tt("mag_unit"), tt("mag_country"))),
                            selected = isolate(input$pls_mode) %||% "unit", inline = TRUE),
               conditionalPanel("input.pls_mode=='unit'",
                                numericInput("pls_input_kg", tt("pls_input_l"), value = isolate(input$pls_input_kg) %||% 150, min = 1, step = 10)),
               conditionalPanel("input.pls_mode=='country'",
                                sliderInput("pls_cap", tt("pls_cap_l"), 5, 50, isolate(input$pls_cap) %||% 15, step = 5)),
               sliderInput("pls_pct_pet", tt("pls_pct_pet_l"), 30, 80, isolate(input$pls_pct_pet) %||% 65, step = 5),
               sliderInput("pls_pct_hdpe", tt("pls_pct_hdpe_l"), 10, 50, isolate(input$pls_pct_hdpe) %||% 25, step = 5),
               sliderInput("pls_yield", tt("pls_yield_l"), 50, 95, isolate(input$pls_yield) %||% 85, step = 5),
               numericInput("pls_buy_p", tt("pls_buy_p_l"), value = isolate(input$pls_buy_p) %||% 2500, min = 0, step = 200),
               numericInput("pls_price_pet", tt("pls_price_pet"), value = isolate(input$pls_price_pet) %||% 8000, min = 500, step = 500),
               numericInput("pls_price_hdpe", tt("pls_price_hdpe"), value = isolate(input$pls_price_hdpe) %||% 6500, min = 500, step = 500),
               numericInput("pls_capex", tt("pls_capex_l"), value = isolate(input$pls_capex) %||% 32000000, min = 0, step = 1000000),
               numericInput("pls_opex", tt("pls_opex_l"), value = isolate(input$pls_opex) %||% 4500000, min = 0, step = 200000),
               div(class = "note", tt("pls_note"))
        ),
        column(8,
               uiOutput("pls_result"),
               br(),
               plotlyOutput("pls_sensitivity", height = 280),
               br(),
               uiOutput("pls_env_impact")
        )
      )
    }
  })
  
  # ---------- Maggot BSF calculator outputs ----------
  mag_calc <- reactive({
    en     <- identical(L(), "en")
    mode   <- input$mag_mode %||% "unit"
    hf     <- input$mag_hf    %||% 5000
    hd_    <- input$mag_hd    %||% 15000
    hg     <- input$mag_hg    %||% 2000
    kurs   <- input$mag_kurs  %||% 16000
    rf     <- (input$mag_rf   %||% 20) / 100
    rk     <- (input$mag_rk   %||% 30) / 100
    rd     <- (input$mag_red  %||% 55) / 100
    capex  <- input$mag_capex %||% 17500000
    opex   <- input$mag_opex  %||% 3000000
    
    # organic kg/day based on mode
    if (mode == "unit") {
      org_kg_day <- input$mag_input_kg %||% 100
    } else {
      cap_pct <- (input$mag_cap %||% 20) / 100
      org_t_yr <- sum(filt()$msw_t_y * filt()$comp_food / 100, na.rm = TRUE)
      org_kg_day <- org_t_yr * cap_pct * 1000 / 365
    }
    
    fresh_kg_day  <- org_kg_day * rf
    dried_kg_day  <- fresh_kg_day * 0.18
    frass_kg_day  <- org_kg_day * rk
    rev_month_idr <- (fresh_kg_day * hf + dried_kg_day * hd_ + frass_kg_day * hg) * 30
    profit_month  <- rev_month_idr - opex
    bep_months    <- if (profit_month > 0) capex / profit_month else Inf
    roi_annual    <- if (capex > 0) (profit_month * 12 / capex) * 100 else 0
    
    list(org_kg = org_kg_day, fresh = fresh_kg_day, dried = dried_kg_day, frass = frass_kg_day,
         rev = rev_month_idr, profit = profit_month, bep = bep_months, roi = roi_annual,
         capex = capex, opex = opex, hf = hf, hd = hd_, hg = hg, kurs = kurs, en = en)
  })
  
  output$mag_result <- renderUI({
    r <- mag_calc()
    card <- function(l, v, unit = "") div(class = "stat", div(class = "v", v), div(class = "l", paste0(l, if (nzchar(unit)) paste0(" (", unit, ")"))))
    fmt_idr <- function(x) paste0("Rp ", format(round(x), big.mark = ".", decimal.mark = ","))
    bep_txt <- if (is.infinite(r$bep)) lx("Tidak mencapai BEP (merugi)", "BEP not reached (loss)") else paste0(round(r$bep, 1), " ", lx("bulan", "months"))
    tagList(
      div(style = "display:flex;flex-wrap:wrap;gap:10px;margin-bottom:12px;",
          card(tt("mag_res_f"),  paste0(round(r$fresh, 1), " kg"), lx("per hari","per day")),
          card(tt("mag_res_d"),  paste0(round(r$dried, 1), " kg"), lx("per hari","per day")),
          card(tt("mag_res_g"),  paste0(round(r$frass, 1), " kg"), lx("per hari","per day")),
          card(tt("mag_rev"),    fmt_idr(r$rev), lx("per bulan","per month")),
          card(tt("mag_profit"), fmt_idr(r$profit), lx("per bulan","per month")),
          card(tt("mag_capex_t"), fmt_idr(r$capex), lx("modal awal","initial invest")),
          card(tt("mag_bep"),    bep_txt),
          card(tt("mag_roi"),    paste0(round(r$roi, 1), "%"), lx("per tahun","per year")))
    )
  })
  
  output$mag_sensitivity <- renderPlotly({
    r    <- mag_calc()
    mults <- c(0.8, 0.9, 1.0, 1.1, 1.2)
    lbls  <- c("-20%", "-10%", "0%", "+10%", "+20%")
    fresh_kg_day <- r$fresh; dried_kg_day <- r$dried; frass_kg_day <- r$frass
    rev_base <- (fresh_kg_day * r$hf + dried_kg_day * r$hd + frass_kg_day * r$hg) * 30
    profits <- sapply(mults, function(m) (rev_base * m - r$opex) / 1e6)
    plot_ly(x = lbls, y = profits, type = "bar",
            marker = list(color = ifelse(profits >= 0, "#2ee6c5", "#e040fb")),
            text = paste0("Rp ", round(profits * 1e6 / 1e6, 2), " jt"),
            hovertemplate = "%{x}<br>%{text}/bulan<extra></extra>") %>%
      layout(title = list(text = tt("mag_sensitivity_t"), font = list(size = 12, color = fcol())),
             xaxis = list(title = lx("Perubahan Harga Jual", "Price Change")),
             yaxis = list(title = lx("Laba/bulan (juta Rp)", "Profit/month (M IDR)")),
             shapes = list(list(type = "line", x0 = -0.5, x1 = 4.5, y0 = 0, y1 = 0,
                                line = list(color = fcol(), width = 1, dash = "dot"))),
             margin = list(t = 35)) %>% thm()
  })
  
  output$mag_env_impact <- renderUI({
    r <- mag_calc()
    org_t_yr <- r$org_kg / 1000 * 365
    trees_eq <- round(org_t_yr * 17)
    div(class = "insight-box",
        div(class = "insight-title", tt("mag_env")),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("%.0f ton/tahun sampah organik terolah → %.0f kg maggot segar, %.0f kg maggot kering, %.0f kg kasgot per tahun",
                  org_t_yr, r$fresh * 365, r$dried * 365, r$frass * 365),
          sprintf("%.0f tonnes/year organic waste processed → %.0f kg fresh larvae, %.0f kg dried larvae, %.0f kg frass per year",
                  org_t_yr, r$fresh * 365, r$dried * 365, r$frass * 365))),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("Setara dengan menggantikan pakan konvensional untuk ~%.0f ton pakan ikan/ternak", org_t_yr * 0.15),
          sprintf("Equivalent to replacing conventional feed for ~%.0f tonnes of fish/livestock feed", org_t_yr * 0.15))),
        div(class = "note", lx(
          "Asumsi: 1 ton sampah organik terolah = 17 pohon tersebat nilai. Angka ilustratif.",
          "Assumption: 1 tonne organic waste diverted = 17 trees saved equivalent. Illustrative figure.")))
  })
  
  output$mag_comp_tbl <- renderUI({
    en <- identical(L(), "en")
    ln <- function(i, e) if (en) e else i
    rows <- list(
      list(ln("Modal awal (skala kecil)", "Initial investment (small scale)"),
           ln("Rp 2-5 juta (komposter)", "IDR 2-5M (composter)"),
           ln("Rp 15-25 juta (rak, kandang, mesin)", "IDR 15-25M (shelves, housing, machine)"),
           ln("Rp 50-200 juta (digester)", "IDR 50-200M (digester)")),
      list(ln("Waktu panen / siklus", "Harvest time / cycle"),
           ln("3-6 minggu", "3-6 weeks"),
           ln("14-18 hari (larva aktif)", "14-18 days (active larvae)"),
           ln("20-30 hari", "20-30 days")),
      list(ln("Produk utama", "Main product"),
           ln("Kompos / pupuk organik", "Compost / organic fertiliser"),
           ln("Maggot segar, maggot kering, kasgot", "Fresh larvae, dried larvae, frass"),
           ln("Biogas (gas, listrik), slurry", "Biogas (gas, electricity), slurry")),
      list(ln("Nilai jual produk", "Product value"),
           ln("Rp 500-1.500/kg", "IDR 500-1,500/kg"),
           ln("Maggot segar Rp 3-8rb/kg; kering Rp 10-20rb/kg", "Fresh IDR 3-8K/kg; dried IDR 10-20K/kg"),
           ln("Gas: harga setara LPG; slurry: pupuk murah", "Gas: LPG price equiv.; slurry: cheap fertiliser")),
      list(ln("Risiko utama", "Main risk"),
           ln("Harga rendah, perlu lahan, butuh petani", "Low price, land needed, needs farmers"),
           ln("Bau, lalat, plastik tercampur, biosekuriti", "Odour, flies, plastic contamination, biosecurity"),
           ln("Biaya investasi tinggi, kebocoran gas, izin", "High capex, gas leaks, permits"))
    )
    tags$table(class = "tbl",
               tags$thead(tags$tr(
                 tags$th(ln("Aspek", "Aspect")),
                 tags$th(ln("\U0001F333 Kompos / Biogas Organik", "\U0001F333 Compost / Organic Biogas")),
                 tags$th(ln("\U0001F41B Maggot BSF", "\U0001F41B BSF Maggot")),
                 tags$th(ln("\U0001F4A7 Biogas Anaerob", "\U0001F4A7 Anaerobic Biogas"))
               )),
               tags$tbody(lapply(rows, function(r) tags$tr(lapply(r, tags$td))))
    )
  })

  # ---------- Compost calculator outputs ----------
  cmp_calc <- reactive({
    en     <- identical(L(), "en")
    mode   <- input$cmp_mode %||% "unit"
    ps     <- input$cmp_price_s %||% 1500
    pl     <- input$cmp_price_l %||% 10000
    ys     <- (input$cmp_yield_s %||% 30) / 100
    yl     <- (input$cmp_yield_l %||% 5) / 100
    capex  <- input$cmp_capex   %||% 12000000
    opex   <- input$cmp_opex    %||% 2500000
    
    if (mode == "unit") {
      org_kg_day <- input$cmp_input_kg %||% 250
    } else {
      cap_pct <- (input$cmp_cap %||% 20) / 100
      org_t_yr <- sum(filt()$msw_t_y * filt()$comp_food / 100, na.rm = TRUE)
      org_kg_day <- org_t_yr * cap_pct * 1000 / 365
    }
    
    solid_kg_day   <- org_kg_day * ys
    liquid_l_day   <- org_kg_day * yl
    solid_mo_kg    <- solid_kg_day * 30
    rev_month_idr  <- (solid_kg_day * ps + liquid_l_day * pl) * 30
    profit_month   <- rev_month_idr - opex
    bep_months     <- if (profit_month > 0) capex / profit_month else Inf
    roi_annual     <- if (capex > 0) (profit_month * 12 / capex) * 100 else 0
    
    list(org_kg = org_kg_day, solid_day = solid_kg_day, solid_mo = solid_mo_kg,
         liquid_day = liquid_l_day, rev = rev_month_idr, profit = profit_month,
         bep = bep_months, roi = roi_annual, capex = capex, opex = opex, ps = ps, pl = pl, en = en)
  })
  
  output$cmp_result <- renderUI({
    r <- cmp_calc()
    card <- function(l, v, unit = "") div(class = "stat", div(class = "v", v), div(class = "l", paste0(l, if (nzchar(unit)) paste0(" (", unit, ")"))))
    fmt_idr <- function(x) paste0("Rp ", format(round(x), big.mark = ".", decimal.mark = ","))
    bep_txt <- if (is.infinite(r$bep)) lx("Tidak mencapai BEP (merugi)", "BEP not reached (loss)") else paste0(round(r$bep, 1), " ", lx("bulan", "months"))
    tagList(
      div(style = "display:flex;flex-wrap:wrap;gap:10px;margin-bottom:12px;",
          card(tt("cmp_res_s_day"), paste0(round(r$solid_day, 1), " kg"), lx("per hari","per day")),
          card(tt("cmp_res_s_mo"),  paste0(format(round(r$solid_mo), big.mark = "."), " kg"), lx("per bulan","per month")),
          card(tt("cmp_res_l_day"), paste0(round(r$liquid_day, 1), " L"), lx("per hari","per day")),
          card(tt("mag_rev"),       fmt_idr(r$rev), lx("per bulan","per month")),
          card(tt("mag_profit"),    fmt_idr(r$profit), lx("per bulan","per month")),
          card(tt("mag_capex_t"),   fmt_idr(r$capex), lx("modal awal","initial invest")),
          card(tt("mag_bep"),       bep_txt),
          card(tt("mag_roi"),       paste0(round(r$roi, 1), "%"), lx("per tahun","per year")))
    )
  })
  
  output$cmp_sensitivity <- renderPlotly({
    r <- cmp_calc()
    mults <- c(0.8, 0.9, 1.0, 1.1, 1.2)
    lbls  <- c("-20%", "-10%", "0%", "+10%", "+20%")
    rev_base <- (r$solid_day * r$ps + r$liquid_day * r$pl) * 30
    profits <- sapply(mults, function(m) (rev_base * m - r$opex) / 1e6)
    plot_ly(x = lbls, y = profits, type = "bar",
            marker = list(color = ifelse(profits >= 0, "#2a9d8f", "#e76f51")),
            text = paste0("Rp ", round(profits, 2), " jt"),
            hovertemplate = "%{x}<br>%{text}/bulan<extra></extra>") %>%
      layout(title = list(text = lx("Sensitivitas Laba terhadap Harga Kompos & Pupuk (±20%)", "Profit Sensitivity to Compost Price (±20%)"), font = list(size = 12, color = fcol())),
             xaxis = list(title = lx("Perubahan Harga Jual", "Price Change")),
             yaxis = list(title = lx("Laba/bulan (juta Rp)", "Profit/month (M IDR)")),
             shapes = list(list(type = "line", x0 = -0.5, x1 = 4.5, y0 = 0, y1 = 0,
                                line = list(color = fcol(), width = 1, dash = "dot"))),
             margin = list(t = 35)) %>% thm()
  })
  
  output$cmp_env_impact <- renderUI({
    r <- cmp_calc()
    org_t_yr <- r$org_kg / 1000 * 365
    div(class = "insight-box",
        div(class = "insight-title", tt("mag_env")),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("%.0f ton/tahun sampah sisa makanan terolah menjadi pupuk organik matang", org_t_yr),
          sprintf("%.0f tonnes/year food waste transformed into mature organic fertiliser", org_t_yr))),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("Mencegah timbulan ~%.1f ton gas metana (CH4) dari pembusukan anaerobik di TPA", org_t_yr * 0.05),
          sprintf("Prevents ~%.1f tonnes of methane (CH4) emissions from anaerobic rotting in open dumps", org_t_yr * 0.05))),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          "Menyuburkan tanah pertanian lokal dan ruang terbuka hijau hotel/kawasan wisata tanpa pupuk kimia sintetis.",
          "Nourishes local agriculture soils and resort greenery without synthetic chemical fertilisers.")))
  })

  # ---------- Plastic calculator outputs ----------
  pls_calc <- reactive({
    en     <- identical(L(), "en")
    mode   <- input$pls_mode %||% "unit"
    p_pet  <- input$pls_price_pet  %||% 8000
    p_hdpe <- input$pls_price_hdpe %||% 6500
    p_buy  <- input$pls_buy_p      %||% 2500
    sh_pet <- (input$pls_pct_pet  %||% 65) / 100
    sh_hdpe<- (input$pls_pct_hdpe %||% 25) / 100
    yield  <- (input$pls_yield    %||% 85) / 100
    capex  <- input$pls_capex     %||% 32000000
    opex   <- input$pls_opex      %||% 4500000
    
    if (mode == "unit") {
      pls_kg_day <- input$pls_input_kg %||% 150
    } else {
      cap_pct <- (input$pls_cap %||% 15) / 100
      pls_t_yr <- sum(filt()$msw_t_y * filt()$comp_plastic / 100, na.rm = TRUE)
      pls_kg_day <- pls_t_yr * cap_pct * 1000 / 365
    }
    
    pet_kg_day     <- pls_kg_day * sh_pet * yield
    hdpe_kg_day    <- pls_kg_day * sh_hdpe * yield
    tot_rec_mo_kg  <- (pet_kg_day + hdpe_kg_day) * 30
    buy_cost_month <- pls_kg_day * p_buy * 30
    rev_month_idr  <- (pet_kg_day * p_pet + hdpe_kg_day * p_hdpe) * 30
    profit_month   <- rev_month_idr - (opex + buy_cost_month)
    bep_months     <- if (profit_month > 0) capex / profit_month else Inf
    roi_annual     <- if (capex > 0) (profit_month * 12 / capex) * 100 else 0
    
    list(pls_kg = pls_kg_day, pet_day = pet_kg_day, hdpe_day = hdpe_kg_day,
         tot_mo = tot_rec_mo_kg, rev = rev_month_idr, profit = profit_month,
         buy_cost = buy_cost_month, bep = bep_months, roi = roi_annual,
         capex = capex, opex = opex, p_pet = p_pet, p_hdpe = p_hdpe, en = en)
  })
  
  output$pls_result <- renderUI({
    r <- pls_calc()
    card <- function(l, v, unit = "") div(class = "stat", div(class = "v", v), div(class = "l", paste0(l, if (nzchar(unit)) paste0(" (", unit, ")"))))
    fmt_idr <- function(x) paste0("Rp ", format(round(x), big.mark = ".", decimal.mark = ","))
    bep_txt <- if (is.infinite(r$bep)) lx("Tidak mencapai BEP (merugi)", "BEP not reached (loss)") else paste0(round(r$bep, 1), " ", lx("bulan", "months"))
    tagList(
      div(style = "display:flex;flex-wrap:wrap;gap:10px;margin-bottom:12px;",
          card(tt("pls_res_pet"),    paste0(round(r$pet_day, 1), " kg"), lx("per hari","per day")),
          card(tt("pls_res_hdpe"),   paste0(round(r$hdpe_day, 1), " kg"), lx("per hari","per day")),
          card(tt("pls_res_tot_mo"), paste0(format(round(r$tot_mo), big.mark = "."), " kg"), lx("per bulan","per month")),
          card(tt("mag_rev"),        fmt_idr(r$rev), lx("per bulan","per month")),
          card(tt("mag_profit"),     fmt_idr(r$profit), lx("per bulan","per month")),
          card(tt("mag_capex_t"),    fmt_idr(r$capex), lx("modal awal","initial invest")),
          card(tt("mag_bep"),        bep_txt),
          card(tt("mag_roi"),        paste0(round(r$roi, 1), "%"), lx("per tahun","per year")))
    )
  })
  
  output$pls_sensitivity <- renderPlotly({
    r <- pls_calc()
    mults <- c(0.8, 0.9, 1.0, 1.1, 1.2)
    lbls  <- c("-20%", "-10%", "0%", "+10%", "+20%")
    rev_base <- (r$pet_day * r$p_pet + r$hdpe_day * r$p_hdpe) * 30
    profits <- sapply(mults, function(m) (rev_base * m - (r$opex + r$buy_cost)) / 1e6)
    plot_ly(x = lbls, y = profits, type = "bar",
            marker = list(color = ifelse(profits >= 0, "#2ee6c5", "#e040fb")),
            text = paste0("Rp ", round(profits, 2), " jt"),
            hovertemplate = "%{x}<br>%{text}/bulan<extra></extra>") %>%
      layout(title = list(text = lx("Sensitivitas Laba terhadap Harga Plastik Daur Ulang (±20%)", "Profit Sensitivity to Recycled Plastic Price (±20%)"), font = list(size = 12, color = fcol())),
             xaxis = list(title = lx("Perubahan Harga Jual", "Price Change")),
             yaxis = list(title = lx("Laba/bulan (juta Rp)", "Profit/month (M IDR)")),
             shapes = list(list(type = "line", x0 = -0.5, x1 = 4.5, y0 = 0, y1 = 0,
                                line = list(color = fcol(), width = 1, dash = "dot"))),
             margin = list(t = 35)) %>% thm()
  })
  
  output$pls_env_impact <- renderUI({
    r <- pls_calc()
    pls_t_yr <- (r$pet_day + r$hdpe_day) * 365 / 1000
    div(class = "insight-box",
        div(class = "insight-title", tt("mag_env")),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("%.1f ton/tahun sampah botol & kemasan plastik dicegah mencemari pantai dan lautan", pls_t_yr),
          sprintf("%.1f tonnes/year plastic bottles & packaging diverted from marine & coastal ecosystems", pls_t_yr))),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          sprintf("Menghemat ~%.1f ton CO2 dibanding memproduksi resin plastik murni (virgin plastic)", pls_t_yr * 1.5),
          sprintf("Saves ~%.1f tonnes of CO2 compared to manufacturing virgin plastic resins", pls_t_yr * 1.5))),
        div(class = "insight-item", div(class = "insight-dot"), lx(
          "Menciptakan lapangan kerja lokal di bidang pemilahan limbah & mendukung bank sampah di kawasan wisata.",
          "Creates green local jobs in waste sorting & supports community waste banks at destinations.")))
  })
  
  output$mag_roadmap <- renderUI({
    en <- identical(L(), "en")
    ln <- function(i, e) if (en) e else i
    choice <- input$biz_calc_choice %||% "maggot"
    
    if (choice == "maggot") {
      steps_road <- list(
        list(day = ln("Hari 1-3", "Day 1-3"),   act = ln("Siapkan media (campuran dedak + sampah organik), isi ke bak/rak", "Prepare substrate (bran + organic waste mix), fill trays")),
        list(day = ln("Hari 1-2", "Day 1-2"),   act = ln("Taruh 500-1.000 telur BSF di atas media (1g telur ≈ 500 telur)", "Place 500-1,000 BSF eggs on substrate (1g eggs ≈ 500 eggs)")),
        list(day = ln("Hari 3-14", "Day 3-14"), act = ln("Larva aktif makan; tambahkan sampah organik setiap hari; jaga suhu 25-35°C, kelembapan 60-70%", "Larvae actively feed; add organic waste daily; maintain 25-35°C, 60-70% humidity")),
        list(day = ln("Hari 14-18", "Day 14-18"), act = ln("PANEN: larva prepupa keluar mencari tempat bertelur → panen di wadah penampung; pisahkan maggot segar dari kasgot", "HARVEST: prepupae crawl out to pupate → collect in container; separate fresh larvae from frass")),
        list(day = ln("Hari 18+", "Day 18+"),  act = ln("Jual segar (pakan langsung), atau keringkan 4-6 jam di 60°C (maggot kering), atau olah kasgot menjadi pupuk butiran", "Sell fresh (direct feed), or dry 4-6h at 60°C (dried larvae), or process frass into granular fertiliser"))
      )
    } else if (choice == "compost") {
      steps_road <- list(
        list(day = ln("Hari 1", "Day 1"), act = ln("Pemilahan sisa makanan dari hotel/resto & pencacahan dengan chopper hingga ukuran 2-3 cm", "Sorting hotel food scraps & chopping to 2-3 cm with chopper machine")),
        list(day = ln("Hari 2-3", "Day 2-3"), act = ln("Pencampuran dengan bahan kaya karbon (sekam/serbuk gergaji/daun kering) & inokulasi starter mikroba EM4", "Mixing with carbon bulking agents (rice husk/sawdust) & inoculating EM4 starter")),
        list(day = ln("Hari 4-14", "Day 4-14"), act = ln("Fermentasi aerob fase termofilik (suhu 55-65°C mematikan patogen), pembalikan rutin 3 hari sekali & jaga aerasi", "Aerobic thermophilic composting (55-65°C sanitises pathogens), routine turning every 3 days")),
        list(day = ln("Hari 15-25", "Day 15-25"), act = ln("Fase pematangan: suhu turun mendekati suhu ruang, warna hitam tanah remah; ekstraksi pupuk organik cair (POC)", "Maturation phase: temperature stabilizes, dark crumbly earth smell; extract liquid organic bio-fertiliser")),
        list(day = ln("Hari 26+", "Day 26+"), act = ln("Pengayakan kompos padat halus, pengemasan karung 5-25 kg, siap dijual ke petani dan lanskap destinasi wisata", "Fine sieving, packaging into 5-25 kg bags, distribution to farms and resort landscaping"))
      )
    } else {
      steps_road <- list(
        list(day = ln("Tahap 1", "Stage 1"), act = ln("Pengumpulan botol dan gelas plastik dari titik drop-off destinasi wisata, hotel, dan bank sampah", "Collecting plastic bottles from resort drop-off stations, hotels, and waste banks")),
        list(day = ln("Tahap 2", "Stage 2"), act = ln("Pemilahan manual berdasarkan jenis polimer: pisahkan botol PET bening, tutup botol HDPE, dan pelepasan label PVC", "Manual sorting by polymer: separate clear PET bottles, HDPE caps, and remove labels")),
        list(day = ln("Tahap 3", "Stage 3"), act = ln("Pencucian air untuk membersihkan sisa minuman manis, minyak, dan kotoran pasir", "Washing process to remove sugary residues, oils, and dirt")),
        list(day = ln("Tahap 4", "Stage 4"), act = ln("Pencacahan dengan mesin crusher menjadi flakes ukuran 8-12 mm ATAU pemadatan dengan mesin press baling", "Crushing into 8-12 mm flakes with crusher machine OR compressing into compact bales")),
        list(day = ln("Tahap 5", "Stage 5"), act = ln("Pengepakan dalam karung jumbo (500 kg) & pengiriman ke pabrik daur ulang polimer untuk diolah jadi serat polyester", "Packing into 500 kg jumbo bags & shipping to recycling plant for fiber extrusion"))
      )
    }
    
    div(class = "opp-grid",
        lapply(seq_along(steps_road), function(i) {
          s <- steps_road[[i]]
          div(class = "opp-card",
              div(class = "opp-num", as.character(i)),
              h4(s$day),
              p(s$act))
        }))
  })
  
  # ---------- TAB: Data & unduh ----------
  DS <- list(merged = W, waste = WASTE, rba = RBA, dba = DBA, dec = DEC, pc = PC)
  output$ui_data <- renderUI({
    keys <- c("ds_merged", "ds_waste", "ds_rba", "ds_dba", "ds_dec", "ds_pc")
    tagList(
      fluidRow(box(width = 12, title = tt("m_data"),
                   selectInput("ds", tt("ds_pick"), choices = setNames(names(DS), vapply(keys, tt, "")),
                               selected = isolate(input$ds) %||% "merged"),
                   downloadButton("dl_csv", tt("dl_csv"), class = "btn-eco"),
                   downloadButton("dl_filt", tt("dl_filt"), class = "btn-eco"),
                   if (requireNamespace("writexl", quietly = TRUE))
                     downloadButton("dl_xlsx", tt("dl_xlsx"), class = "btn-eco")
                   else div(class = "note", 'Excel: install.packages("writexl")'),
                   br(), br(), DTOutput("tbl"))))
  })
  cur_ds <- reactive(DS[[input$ds %||% "merged"]])
  output$tbl <- renderDT(datatable(cur_ds(), rownames = FALSE, filter = "top",
                                   options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_csv <- downloadHandler(filename = function() paste0(input$ds %||% "merged", ".csv"),
                                   content = function(file) write.csv(cur_ds(), file, row.names = FALSE, na = ""))
  output$dl_filt <- downloadHandler(filename = function() "merged_filtered_region.csv",
                                    content = function(file) write.csv(filt(), file, row.names = FALSE, na = ""))
  output$dl_xlsx <- downloadHandler(filename = function() "dashboard_wisata_data.xlsx",
                                    content = function(file) writexl::write_xlsx(DS, file))
  
  # ================================================================
  # FITUR A — Compare Countries
  # ================================================================
  output$ui_compare <- renderUI({
    choices_m <- setNames(names(REGV), vapply(names(REGV), vlab, ""))
    countries_sorted <- W[order(W$country), c("iso3","country")]
    countries_sorted <- countries_sorted[!is.na(countries_sorted$iso3), ]
    tagList(
      fluidRow(box(width = 12, title = tt("cmp_title"),
                   fluidRow(
                     column(6, selectizeInput("cmp_countries", tt("cmp_pick"),
                                              choices = setNames(countries_sorted$iso3, countries_sorted$country),
                                              selected = c("IDN","MYS","THA"),
                                              multiple = TRUE, options = list(maxItems = 3, plugins = list("remove_button")))),
                     column(6, selectInput("cmp_metric", tt("cmp_metric"),
                                           choices = choices_m, selected = "msw_kg_cap_day"))
                   ),
                   plotlyOutput("cmp_plot", height = 380),
                   uiOutput("cmp_interp"),
                   viz_src("World Bank (2026); Nature Communications (2024)")
      ))
    )
  })
  
  output$cmp_plot <- renderPlotly({
    isos <- input$cmp_countries
    met  <- input$cmp_metric %||% "msw_kg_cap_day"
    if (is.null(isos) || length(isos) < 2) return(empty_plot(lx("Pilih 2-3 negara","Select 2-3 countries")))
    d <- W[W$iso3 %in% isos & !is.na(W[[met]]), ]
    if (nrow(d) == 0) return(empty_plot(lx("Data tidak tersedia untuk kombinasi ini","No data for this combination")))
    d$country <- factor(d$country, levels = d$country[order(d[[met]])])
    cols <- c("#e040fb","#2ee6c5","#7c4dff")
    plot_ly(d, x = ~country, y = d[[met]], type = "bar", color = ~country,
            colors = cols[seq_len(nrow(d))],
            text = paste0(d$country, ": ", signif(d[[met]], 4)),
            hovertemplate = "%{text}<extra></extra>") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = vlab(met)), showlegend = FALSE,
             margin = list(t = 20)) %>% thm()
  })
  
  output$cmp_interp <- renderUI({
    isos <- input$cmp_countries
    met  <- input$cmp_metric %||% "msw_kg_cap_day"
    if (is.null(isos) || length(isos) < 2) return(NULL)
    d <- W[W$iso3 %in% isos & !is.na(W[[met]]), ]
    if (nrow(d) == 0) return(NULL)
    best <- d$country[which.min(abs(d[[met]] - max(d[[met]])))]
    low  <- d$country[which.min(d[[met]])]
    interp(lx(sprintf("Nilai tertinggi: %s (%.2f). Nilai terendah: %s (%.2f) untuk indikator %s.",
                      best, max(d[[met]]), low, min(d[[met]]), vlab(met)),
              sprintf("Highest: %s (%.2f). Lowest: %s (%.2f) for indicator %s.",
                      best, max(d[[met]]), low, min(d[[met]]), vlab(met))))
  })
  
  # ================================================================
  # FITUR B — Sustainability Scorecard
  # ================================================================
  output$ui_scorecard <- renderUI({
    countries_sorted <- W[order(W$country), c("iso3","country")]
    countries_sorted <- countries_sorted[!is.na(countries_sorted$iso3), ]
    tagList(
      fluidRow(box(width = 12, title = tt("sc_title"),
                   selectInput("sc_country", tt("sc_country"),
                               choices = setNames(countries_sorted$iso3, countries_sorted$country),
                               selected = sel_iso()),
                   uiOutput("sc_cards"),
                   div(class = "note", tt("sc_note")),
                   viz_src("World Bank (2026); Nature Communications (2024)")
      ))
    )
  })
  
  output$sc_cards <- renderUI({
    iso <- input$sc_country %||% sel_iso()
    row <- W[W$iso3 == iso, ]
    if (nrow(row) == 0) return(div(class="note","-"))
    
    dims <- list(
      list(key = "msw_kg_cap_day", good_low = TRUE,  label = lx("Sampah per kapita","Waste per capita")),
      list(key = "treat_recycling", good_low = FALSE, label = lx("Daur ulang %","Recycling %")),
      list(key = "treat_open_dump", good_low = TRUE,  label = lx("Open dump %","Open dump %")),
      list(key = "collect_total_waste", good_low = FALSE, label = lx("Cakupan pengumpulan","Collection coverage")),
      list(key = "comp_food", good_low = TRUE,       label = lx("Sampah organik %","Organic waste %")),
      list(key = "cf_tcap",   good_low = TRUE,       label = lx("Emisi wisata/kapita","Tourism emission/cap"))
    )
    reg <- W[W$region == (row$region[1] %||% ""), ]
    
    grade_colors <- c(A="#2ee6c5", B="#7c4dff", C="#e9c46a", D="#f4a261", E="#e76f51")
    grade_lbl <- c(A=lx("Sangat Baik","Excellent"), B=lx("Baik","Good"), C=lx("Cukup","Fair"), D=lx("Perlu Perbaikan","Needs Work"), E=lx("Kritis","Critical"))
    
    cards_ui <- lapply(dims, function(d) {
      v    <- row[[d$key]][1]
      regv <- reg[[d$key]]
      if (is.na(v)) return(NULL)
      pct <- sum(W[[d$key]] < v, na.rm=TRUE) / sum(!is.na(W[[d$key]])) * 100
      if (d$good_low) pct <- 100 - pct  # lower is better → flip percentile
      g <- if (pct >= 80) "A" else if (pct >= 60) "B" else if (pct >= 40) "C" else if (pct >= 20) "D" else "E"
      reg_avg <- mean(regv, na.rm=TRUE)
      div(class="opp-card", style=paste0("border-top:3px solid ",grade_colors[g],";"),
          div(style=paste0("font-size:28px;font-weight:900;color:",grade_colors[g],";"), g),
          div(style="font-weight:700;font-size:13px;margin:4px 0;", d$label),
          div(class="note", grade_lbl[g]),
          div(class="kpi-row", tt("sc_pct"), strong(paste0(round(pct), "%"))),
          div(class="kpi-row", lx("Nilai negara","Country value"), strong(signif(v,4))),
          div(class="kpi-row", tt("sc_avg"), strong(signif(reg_avg,4))))
    })
    div(class="opp-grid", cards_ui)
  })
  
  # ================================================================
  # FITUR C — What-If Simulator
  # ================================================================
  output$ui_simulator <- renderUI({
    tagList(
      fluidRow(box(width = 12, title = tt("sim_title"),
                   fluidRow(
                     column(4,
                            radioButtons("sim_scope_c", tt("biz_scope"),
                                         choices = setNames(c("country","filter"), c(tt("scope_c"), tt("scope_f"))),
                                         selected = isolate(input$sim_scope_c) %||% "country", inline = TRUE),
                            sliderInput("sim_recycle", tt("sim_recycle"), 0, 100, isolate(input$sim_recycle) %||% 50, step = 5),
                            sliderInput("sim_compost", tt("sim_compost"), 0, 100, isolate(input$sim_compost) %||% 20, step = 5),
                            sliderInput("sim_dump",   tt("sim_dump"),    0, 100, isolate(input$sim_dump)    %||% 30, step = 5),
                            div(class="note", tt("sim_note"))
                     ),
                     column(8,
                            uiOutput("sim_kpi"),
                            br(),
                            plotlyOutput("sim_plot", height = 320)
                     )
                   ),
                   viz_src("World Bank (2026)")
      ))
    )
  })
  
  sim_data <- reactive({
    scope <- input$sim_scope_c %||% "country"
    d <- if (scope == "country") W[W$iso3 == sel_iso(), ] else filt()
    validate(need(nrow(d) > 0 && sum(!is.na(d$msw_t_y)) > 0, lx("Data tidak tersedia","No data")))
    msw <- sum(d$msw_t_y, na.rm=TRUE)
    cur_r <- median(d$treat_recycling, na.rm=TRUE)
    cur_c <- median(d$treat_compost,   na.rm=TRUE)
    cur_d <- median(d$treat_open_dump, na.rm=TRUE)
    tgt_r <- input$sim_recycle %||% 50
    tgt_c <- input$sim_compost %||% 20
    tgt_d <- input$sim_dump    %||% 30
    saved_r <- pmax(0, (tgt_r - cur_r) / 100) * msw
    saved_c <- pmax(0, (tgt_c - cur_c) / 100) * msw
    reduced_d <- pmax(0, min(tgt_d, cur_d) / 100) * msw
    list(msw=msw, cur_r=cur_r, cur_c=cur_c, cur_d=cur_d,
         tgt_r=tgt_r, tgt_c=tgt_c, tgt_d=tgt_d,
         saved_r=saved_r, saved_c=saved_c, reduced_d=reduced_d,
         total_saved = saved_r + saved_c + reduced_d,
         name = if (scope=="country") W$country[W$iso3==sel_iso()][1] else paste0(tt("scope_f")," (n=",nrow(d),")"))
  })
  
  output$sim_kpi <- renderUI({
    s <- sim_data()
    total <- s$total_saved
    trees <- round(total * 17)
    card <- function(l, v) div(class="stat", div(class="v",v), div(class="l",l))
    tagList(div(class="txt", strong(s$name)),
            div(style="display:flex;flex-wrap:wrap;gap:10px;",
                card(tt("sim_saved"),  paste0(format(round(total/1e6,2),nsmall=2), " ", lx("juta ton/th","M t/yr"))),
                card(tt("sim_trees"),  format(trees, big.mark=",")),
                card(lx("Daur ulang: dihemat","Recycling diverted"), paste0(format(round(s$saved_r),big.mark=",")," t")),
                card(lx("Kompos: dihemat","Compost diverted"),    paste0(format(round(s$saved_c),big.mark=",")," t")),
                card(lx("Open dump: dikurangi","Open dump reduced"), paste0(format(round(s$reduced_d),big.mark=",")," t"))))
  })
  
  output$sim_plot <- renderPlotly({
    s <- sim_data()
    cats <- lx(c("Daur ulang\n(saat ini)","Kompos\n(saat ini)","Open dump\n(saat ini)",
                 "Daur ulang\n(target)","Kompos\n(target)","TPA berkurang"),
               c("Recycling\n(current)","Compost\n(current)","Open dump\n(current)",
                 "Recycling\n(target)","Compost\n(target)","Landfill reduced"))
    vals <- c(s$cur_r/100*s$msw, s$cur_c/100*s$msw, s$cur_d/100*s$msw,
              s$tgt_r/100*s$msw, s$tgt_c/100*s$msw, s$reduced_d) / 1e6
    cols <- c(PAL$blue,PAL$cyan,PAL$magenta, "#2ee6c5","#7c4dff","#e9c46a")
    plot_ly(x = cats, y = vals, type = "bar",
            marker = list(color = cols),
            hovertemplate = paste0("%{x}<br>%{y:.2f} ", lx("juta ton","M t"), "<extra></extra>")) %>%
      layout(xaxis = list(title=""), yaxis = list(title=lx("Juta ton/tahun","M tonnes/year")),
             shapes = list(list(type="line", x0=2.5, x1=2.5, y0=0, y1=max(vals)*1.1,
                                line=list(color=fcol(), width=1.5, dash="dash"))),
             margin = list(t=20)) %>% thm()
  })
  
  # ================================================================
  # FITUR G — Indonesia dalam Fokus (ASEAN)
  # ================================================================
  ASEAN_ISO <- c("IDN","MYS","THA","PHL","VNM","SGP","MMR","KHM","LAO","BRN")
  ASEAN_DATA <- reactive({ W[W$iso3 %in% ASEAN_ISO & !is.na(W$iso3), ] })
  
  output$ui_indonesia <- renderUI({
    tagList(
      fluidRow(box(width = 12, title = tt("idn_title"),
                   uiOutput("idn_rank_cards"),
                   br(),
                   selectInput("idn_metric", tt("cmp_metric"),
                               choices = setNames(names(REGV), vapply(names(REGV), vlab, "")),
                               selected = "msw_kg_cap_day"),
                   plotlyOutput("idn_plot", height = 380),
                   div(class="note", tt("idn_note")),
                   viz_src("World Bank (2026); Nature Communications (2024)")
      ))
    )
  })
  
  output$idn_rank_cards <- renderUI({
    da <- ASEAN_DATA()
    idn <- da[da$iso3 == "IDN", ]
    if (nrow(idn) == 0) return(div(class="note", "Data Indonesia tidak tersedia"))
    dims <- list(
      list(key="msw_kg_cap_day", good_low=TRUE,  label=lx("Sampah/kapita","Waste/cap")),
      list(key="treat_recycling", good_low=FALSE, label=lx("Daur ulang","Recycling")),
      list(key="treat_open_dump", good_low=TRUE,  label=lx("Open dump","Open dump")),
      list(key="comp_food",       good_low=TRUE,  label=lx("Sampah organik","Food waste")),
      list(key="cf_tcap",         good_low=TRUE,  label=lx("Emisi wisata/kap","Tourism CO2/cap")),
      list(key="collect_total_waste", good_low=FALSE, label=lx("Pengumpulan","Collection"))
    )
    cards_ui <- lapply(dims, function(d) {
      v <- idn[[d$key]][1]
      if (is.na(v)) return(NULL)
      col_v <- da[[d$key]]
      rk <- if (d$good_low) rank(col_v, na.last="keep")[da$iso3=="IDN"]
      else rank(-col_v, na.last="keep")[da$iso3=="IDN"]
      rk <- as.integer(rk)
      n  <- sum(!is.na(col_v))
      col <- if (rk <= 3) "#2ee6c5" else if (rk <= 6) "#e9c46a" else "#e76f51"
      div(class="opp-card", style=paste0("border-top:3px solid ",col,";"),
          div(style=paste0("font-size:26px;font-weight:900;color:",col,";"), paste0("#",rk)),
          div(style="font-weight:700;font-size:12px;margin:4px 0;", d$label),
          div(class="note", lx(sprintf("dari %d negara ASEAN",n), sprintf("of %d ASEAN countries",n))),
          div(class="kpi-row", lx("Nilai IDN","IDN value"), strong(signif(v,4))))
    })
    div(class="opp-grid", cards_ui)
  })
  
  output$idn_plot <- renderPlotly({
    met <- input$idn_metric %||% "msw_kg_cap_day"
    da  <- ASEAN_DATA()
    da  <- da[!is.na(da[[met]]), ]
    if (nrow(da) == 0) return(empty_plot("-"))
    da  <- da[order(-da[[met]]), ]
    da$country <- factor(da$country, levels = rev(da$country))
    cols <- ifelse(da$iso3 == "IDN", "#e040fb", "#7c4dff")
    plot_ly(da, y=~country, x=da[[met]], type="bar", orientation="h",
            source = "idn_plot", key = da$iso3,
            marker=list(color=cols),
            text=paste0(da$country,": ",signif(da[[met]],4)),
            hovertemplate="%{text}<extra></extra>") %>%
      layout(xaxis=list(title=vlab(met)), yaxis=list(title=""),
             margin=list(l=120,t=20)) %>% thm()
  })

  observeEvent(event_data("plotly_click", source = "idn_plot"), {
    ed <- event_data("plotly_click", source = "idn_plot")
    if (!is.null(ed)) {
      clicked_iso <- ed$key
      if (is.null(clicked_iso) && !is.null(ed$pointNumber)) {
        met <- input$idn_metric %||% "msw_kg_cap_day"
        da  <- ASEAN_DATA(); da <- da[!is.na(da[[met]]), ]; da <- da[order(-da[[met]]), ]
        levels_ordered <- rev(da$country)
        pt_idx <- ed$pointNumber + 1
        if (pt_idx <= length(levels_ordered)) {
          c_name <- as.character(levels_ordered[pt_idx])
          clicked_iso <- da$iso3[da$country == c_name][1]
        }
      }
      if (!is.null(clicked_iso)) {
        updateSelectInput(session, "country", selected = clicked_iso)
        updateSelectInput(session, "sc_country", selected = clicked_iso)
      }
    }
  })
  
  # ================================================================
  # GLOSSARY
  # ================================================================
  output$ui_glossary <- renderUI({
    en <- identical(L(), "en")
    ln <- function(i, e) if (en) e else i
    terms <- list(
      list("RBA", ln("Residence-Based Accounting: metode perhitungan emisi karbon wisata berdasarkan negara asal (tempat tinggal) wisatawan. Emisi diatribusikan ke negara yang wisatawannya melakukan perjalanan.",
                     "Residence-Based Accounting: tourism carbon emission accounting method based on tourists' country of origin. Emissions are attributed to the country whose residents travel.")),
      list("DBA", ln("Destination-Based Accounting: metode perhitungan emisi karbon wisata berdasarkan negara tujuan wisata. Emisi diatribusikan ke negara yang dikunjungi wisatawan.",
                     "Destination-Based Accounting: tourism carbon emission accounting based on the destination country. Emissions are attributed to the country being visited.")),
      list("LMDI", ln("Logarithmic Mean Divisia Index: metode dekomposisi yang memisahkan perubahan emisi menjadi kontribusi dari tiap faktor pendorong (teknologi, pengeluaran, populasi, dll.) tanpa sisa yang tidak terpaskan.",
                      "Logarithmic Mean Divisia Index: a decomposition method that separates emission changes into contributions from each driver (technology, expenditure, population, etc.) with no unexplained residual.")),
      list("EEIO", ln("Environmentally Extended Input-Output: model ekonomi yang melacak aliran barang dan jasa di seluruh rantai pasok dan mengalikannya dengan koefisien emisi per sektor untuk menghitung jejak karbon total.",
                      "Environmentally Extended Input-Output: an economic model that traces flows of goods and services through the full supply chain and multiplies them by per-sector emission coefficients to calculate the total carbon footprint.")),
      list("EPR", ln("Extended Producer Responsibility: kebijakan yang mewajibkan produsen bertanggung jawab atas pengelolaan produknya di akhir masa pakai (daur ulang, penarikan, pemrosesan).",
                     "Extended Producer Responsibility: a policy that makes producers responsible for end-of-life management of their products (recycling, take-back, processing).")),
      list("MSW", ln("Municipal Solid Waste: sampah padat perkotaan yang dihasilkan oleh rumah tangga, kantor, dan usaha kecil di wilayah perkotaan. Tidak termasuk sampah industri besar atau limbah berbahaya.",
                     "Municipal Solid Waste: solid waste generated by households, offices and small businesses in urban areas. Does not include large industrial waste or hazardous materials.")),
      list("BSF / Maggot", ln("Black Soldier Fly (Hermetia illucens): serangga yang larvanya (maggot) dapat mengurai sampah organik secara efisien dalam 14-18 hari, menghasilkan protein pakan ternak dan pupuk organik (kasgot).",
                              "Black Soldier Fly (Hermetia illucens): an insect whose larvae (maggot) can efficiently decompose organic waste in 14-18 days, producing livestock-feed protein and organic fertiliser (frass).")),
      list("BEP", ln("Break-Even Point: titik impas, yaitu titik di mana total pendapatan sama dengan total biaya (modal + operasional). Di bawah BEP usaha merugi; di atas BEP usaha untung.",
                     "Break-Even Point: the point where total revenue equals total costs (capital + operating). Below BEP the business loses money; above it, the business makes a profit.")),
      list("ROI", ln("Return on Investment: ukuran pengembalian investasi, dihitung sebagai (laba tahunan / modal awal) × 100%. ROI 50% berarti modal kembali dalam 2 tahun.",
                     "Return on Investment: a measure of investment return, calculated as (annual profit / initial capital) × 100%. ROI of 50% means capital is recouped in 2 years.")),
      list("Open dump", ln("Pembuangan terbuka: cara pembuangan sampah dengan menumpuknya di lahan terbuka tanpa perlindungan lingkungan (tidak ada lapisan bawah, tidak ada pengolahan lindi, tidak ada penutup tanah).",
                           "Open dump: waste disposal by piling waste in an open area without environmental protection (no liner, no leachate treatment, no soil cover).")),
      list("Sanitary landfill", ln("Tempat pembuangan akhir saniter: TPA modern dengan lapisan impermeabel, sistem pengolahan lindi, dan penutup tanah harian untuk meminimalkan dampak lingkungan.",
                                   "Sanitary landfill: a modern landfill with an impermeable liner, leachate treatment system and daily soil cover to minimise environmental impact."))
    )
    tagList(
      fluidRow(box(width = 12, title = tt("glo_title"),
                   tags$table(class="tbl",
                              tags$thead(tags$tr(tags$th(tt("glo_term")), tags$th(tt("glo_def")))),
                              tags$tbody(lapply(terms, function(t)
                                tags$tr(tags$td(strong(t[[1]])), tags$td(t[[2]])))))
      ))
    )
  })
  
  # ---------- TAB: Profil Tim ----------
  output$ui_profile <- renderUI({
    en <- identical(L(), "en"); ln <- function(i, e) if (en) e else i
    rings <- c("#e040fb", "#2ee6c5", "#7c4dff")
    cards <- lapply(seq_len(nrow(AUTHORS)), function(i) {
      src <- photo_src(AUTHORS$photo[i])
      inner <- if (!is.null(src)) tags$img(src = src, alt = AUTHORS$name[i])
      else div(class = "ph", span(class = "ini", initials(AUTHORS$name[i])), span(class = "soon", tt("photo_soon")))
      box(width = 4, title = paste(tt("auth_one"), i),
          div(class = "prof",
              div(class = "ring", style = paste0("--ring:", rings[(i - 1) %% 3 + 1], ";"), div(class = "face", inner)),
              div(class = "pname", AUTHORS$name[i]),
              div(class = "pmeta", paste0(tt("nim"), ": ", AUTHORS$nim[i])),
              div(class = "pchips", span(class = "pchip", AUTHORS$class[i]), span(class = "pchip", tt("auth_lbl")))))
    })
    parts <- list(
      list(k = "tp1_t", b = ln("Menilai seberapa besar pengaruh kegiatan wisata terhadap lingkungan memakai angka, bukan perkiraan. Di dashboard ini wujudnya berupa perbandingan antarnegara, heat map, dan regresi.",
                               "Measuring how much tourism affects the environment using numbers rather than guesses. In this dashboard it appears as cross-country comparison, heat maps and regression.")),
      list(k = "tp2_t", b = ln(sprintf("Perjalanan wisata domestik, keluar negeri (outbound), dan masuk (inbound), termasuk pengeluaran wisatawan dan penggunaan kendaraan pribadi. Emisi wisata global naik dari %s Mt (2009) menjadi %s Mt (2019).", fmt(F09), fmt(F19)),
                               sprintf("Domestic, outbound and inbound tourist trips, including tourist spending and private-vehicle use. Global tourism emissions rose from %s Mt (2009) to %s Mt (2019).", fmt(F09), fmt(F19)))),
      list(k = "tp3_t", b = ln("Dua tekanan lingkungan yang dipilih adalah sampah padat dan emisi karbon. Dampak lain seperti air, energi, dan keanekaragaman hayati belum tercakup oleh data ini.",
                               "The two environmental pressures chosen are solid waste and carbon emissions. Other impacts such as water, energy and biodiversity are not covered by this data.")),
      list(k = "tp4_t", b = ln(sprintf("Jumlah sampah padat perkotaan (MSW) yang dihasilkan, dalam ton/tahun dan kg/kapita/hari, beserta komposisi, cara pengolahan, dan proyeksinya sampai 2050. Sumber: World Bank What a Waste 3.0 (%d negara/wilayah).", nrow(WASTE)),
                               sprintf("The amount of municipal solid waste (MSW) generated, in tonnes/year and kg/capita/day, with its composition, treatment and projections to 2050. Source: World Bank What a Waste 3.0 (%d countries/territories).", nrow(WASTE)))),
      list(k = "tp5_t", b = ln("Jejak karbon perjalanan wisata (Mt CO2), dihitung menurut asal wisatawan (RBA) dan tujuan wisata (DBA), serta lima pendorong perubahannya 2009-2019: teknologi, rantai pasok, pengeluaran, populasi, dan kendaraan pribadi.",
                               "The carbon footprint of tourist travel (Mt CO2), counted by tourist origin (RBA) and destination (DBA), plus five drivers of change in 2009-2019: technology, supply chain, expenditure, population and private vehicles.")),
      list(k = "tp6_t", b = ln("Judul menekankan kawasan wisata, tetapi data yang tersedia berskala negara. Maka dashboard ini membandingkan negara sebagai gambaran global; data lokal suatu destinasi dapat ditambahkan untuk analisis yang lebih tajam.",
                               "The title stresses tourism areas, but the available data is country-level. This dashboard therefore compares countries as a global picture; local destination data can be added for sharper analysis."))
    )
    goals <- list(
      ln(sprintf("Menggambarkan besar emisi karbon wisata dan pendorongnya (menu %s, %s).", tt("m_carbon"), tt("m_drivers")),
         sprintf("Describe the size of tourism carbon emissions and their drivers (menus %s, %s).", tt("m_carbon"), tt("m_drivers"))),
      ln(sprintf("Menggambarkan timbulan sampah, komposisi, dan pengolahannya (menu %s, %s).", tt("m_waste"), tt("m_heat")),
         sprintf("Describe waste generation, composition and treatment (menus %s, %s).", tt("m_waste"), tt("m_heat"))),
      ln(sprintf("Menguji hubungan antara sampah, emisi wisata, dan pendapatan negara (menu %s).", tt("m_reg")),
         sprintf("Test the relationship between waste, tourism emissions and national income (menu %s).", tt("m_reg"))),
      ln(sprintf("Menunjukkan dua peluang usaha dan perkiraan pendapatannya (menu %s).", tt("m_biz")),
         sprintf("Show two business opportunities and their projected revenue (menu %s).", tt("m_biz"))),
      ln(sprintf("Menyediakan data untuk diunduh agar analisis dapat diulang (menu %s).", tt("m_data")),
         sprintf("Provide downloadable data so the analysis can be repeated (menu %s).", tt("m_data")))
    )
    tagList(
      fluidRow(cards),
      fluidRow(box(width = 12, title = tt("tt_h"),
                   div(class = "quote", tt("title")),
                   div(class = "opp-grid", lapply(parts, function(p) div(class = "opp-card", h4(tt(p$k)), p(p$b)))))),
      fluidRow(box(width = 12, title = tt("goal_h"), tags$ol(class = "goal-list", lapply(goals, tags$li))))
    )
  })
  
  # ---------- TAB: Sumber Artikel ----------
  arts <- reactiveVal(read_articles())
  del_target <- reactiveVal(NULL)
  TYPES <- c("Jurnal / Journal", "Laporan / Report", "Buku / Book", "Tesis / Thesis", "Berita / News", "Lainnya / Other")
  
  output$ui_articles <- renderUI({
    tagList(
      fluidRow(
        box(width = 4, title = tt("art_add"),
            textInput("art_title", tt("art_title")),
            textInput("art_authors", tt("art_authors")),
            fluidRow(column(6, numericInput("art_year", tt("art_year"), value = as.integer(format(Sys.Date(), "%Y")), min = 1900, max = 2100, step = 1)),
                     column(6, selectInput("art_type", tt("art_type"), choices = TYPES))),
            selectInput("art_topic_new", tt("art_topic"), choices = TOPICS),
            textInput("art_link", tt("art_link"), placeholder = "https://doi.org/..."),
            fileInput("art_pdf", tt("art_pdf"), accept = c(".pdf", "application/pdf"),
                      buttonLabel = tt("art_pdf_btn"), placeholder = tt("art_pdf_ph")),
            textAreaInput("art_note", tt("art_note"), rows = 3),
            actionButton("art_save", tt("art_save"), class = "btn-eco")),
        box(width = 8, title = tt("art_list"),
            radioButtons("art_topic", NULL, inline = TRUE, selected = isolate(input$art_topic) %||% "ALL",
                         choices = setNames(c("ALL", TOPICS), c(tt("art_all"), TOPICS))),
            textInput("art_q", tt("art_search")),
            uiOutput("art_cards"),
            div(style = "margin-top:10px;",
                downloadButton("dl_art", tt("art_dl"), class = "btn-eco"),
                downloadButton("dl_refs", tt("art_dl_refs"), class = "btn-eco")))
      ),
      fluidRow(
        box(width = 6, title = tt("art_refs"), uiOutput("art_refs")),
        box(width = 6, title = tt("art_preview"), uiOutput("art_pdfview"))
      ))
  })
  
  output$art_cards <- renderUI({
    d <- arts(); q <- tolower(trimws(input$art_q %||% ""))
    if (nzchar(q)) d <- d[grepl(q, tolower(paste(d$title, d$authors, d$note)), fixed = TRUE), , drop = FALSE]
    tp <- input$art_topic %||% "ALL"
    if (tp != "ALL") d <- d[d$topic == tp, , drop = FALSE]
    if (nrow(d) == 0) return(div(class = "note", tt("art_empty")))
    yr <- suppressWarnings(as.integer(d$year))
    d <- d[order(-yr, d$title, na.last = TRUE), , drop = FALSE]
    div(class = "art-list", lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      div(class = "art-card",
          div(class = "art-type", paste(c(r$type, r$topic)[nzchar(c(r$type, r$topic))], collapse = " | ")),
          h4(r$title),
          if (startsWith(r$title, INCOMPLETE)) div(span(class = "badge-diff", tt("art_incomplete"))),
          div(class = "art-meta", paste0(r$authors, if (nzchar(r$year)) paste0(" (", r$year, ")") else "")),
          if (nzchar(r$note)) p(r$note),
          div(class = "art-btns",
              if (nzchar(r$link)) tags$a(href = r$link, target = "_blank", rel = "noopener", class = "btn btn-eco btn-sm", tt("art_open_link")),
              if (nzchar(r$pdf)) tags$a(href = paste0("pdfsumber/", r$pdf), target = "_blank", class = "btn btn-eco btn-sm", tt("art_open_pdf")),
              tags$a(href = "#", class = "art-del",
                     onclick = sprintf("Shiny.setInputValue('art_edit_id','%s',{priority:'event'});return false;", r$id), tt("art_edit")),
              tags$a(href = "#", class = "art-del",
                     onclick = sprintf("Shiny.setInputValue('art_del_id','%s',{priority:'event'});return false;", r$id), tt("art_del"))))
    }))
  })
  
  observeEvent(input$art_save, {
    ttl <- trimws(input$art_title %||% ""); lk <- trimws(input$art_link %||% "")
    has_pdf <- !is.null(input$art_pdf)
    if (!nzchar(ttl) || (!nzchar(lk) && !has_pdf)) { showNotification(tt("art_need"), type = "error"); return() }
    if (nzchar(lk)) {
      if (grepl("^10[.]", lk)) lk <- paste0("https://doi.org/", lk)
      if (!grepl("^https?://", lk, ignore.case = TRUE)) { showNotification(tt("art_badlink"), type = "error"); return() }
    }
    pdf <- ""
    if (has_pdf) {
      if (!grepl("[.]pdf$", input$art_pdf$name, ignore.case = TRUE)) { showNotification(tt("art_notpdf"), type = "error"); return() }
      stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
      pdf <- paste0(stamp, "_", gsub("[^A-Za-z0-9._-]", "_", input$art_pdf$name))
      file.copy(input$art_pdf$datapath, file.path("www", "artikel", pdf), overwrite = TRUE)
    }
    new <- data.frame(id = paste0("u", format(Sys.time(), "%Y%m%d%H%M%S"), sample(100:999, 1)),
                      title = ttl, authors = trimws(input$art_authors %||% ""), year = as.character(input$art_year %||% ""),
                      type = input$art_type %||% "", link = lk, pdf = pdf, note = trimws(input$art_note %||% ""),
                      added = format(Sys.Date()), topic = input$art_topic_new %||% "", stringsAsFactors = FALSE)
    d <- rbind(arts(), new)
    write_articles(d); arts(d)
    for (id in c("art_title", "art_authors", "art_link", "art_note")) updateTextInput(session, id, value = "")
    showNotification(tt("art_saved"), type = "message")
  })
  
  edit_target <- reactiveVal(NULL)
  observeEvent(input$art_edit_id, {
    d <- arts(); r <- d[d$id == input$art_edit_id, , drop = FALSE]
    if (nrow(r) == 0) return()
    edit_target(r$id[1])
    showModal(modalDialog(title = tt("art_edit_t"), easyClose = TRUE,
                          textInput("ed_title", tt("art_title"), value = r$title[1], width = "100%"),
                          textInput("ed_authors", tt("art_authors"), value = r$authors[1], width = "100%"),
                          fluidRow(column(4, textInput("ed_year", tt("art_year"), value = r$year[1])),
                                   column(8, selectInput("ed_topic", tt("art_topic"), choices = TOPICS, selected = if (r$topic[1] %in% TOPICS) r$topic[1] else TOPICS[3]))),
                          textInput("ed_link", tt("art_link"), value = r$link[1], width = "100%"),
                          textAreaInput("ed_note", tt("art_note"), value = r$note[1], rows = 3, width = "100%"),
                          footer = tagList(modalButton(tt("art_cancel")), actionButton("art_edit_ok", tt("art_update"), class = "btn-eco"))))
  })
  observeEvent(input$art_edit_ok, {
    id <- edit_target(); d <- arts(); j <- which(d$id == id)
    if (length(j) == 1) {
      lk <- trimws(input$ed_link %||% "")
      if (grepl("^10[.]", lk)) lk <- paste0("https://doi.org/", lk)
      if (nzchar(lk) && !grepl("^https?://", lk, ignore.case = TRUE)) { showNotification(tt("art_badlink"), type = "error"); return() }
      d$title[j] <- trimws(input$ed_title %||% d$title[j]); d$authors[j] <- trimws(input$ed_authors %||% "")
      d$year[j] <- trimws(input$ed_year %||% ""); d$topic[j] <- input$ed_topic %||% d$topic[j]
      d$link[j] <- lk; d$note[j] <- trimws(input$ed_note %||% "")
      write_articles(d); arts(d)
      showNotification(tt("art_updated"), type = "message")
    }
    edit_target(NULL); removeModal()
  })
  
  observeEvent(input$art_del_id, {
    del_target(input$art_del_id)
    showModal(modalDialog(title = tt("art_del_t"), tt("art_del_q"), easyClose = TRUE,
                          footer = tagList(modalButton(tt("art_cancel")), actionButton("art_del_ok", tt("art_del"), class = "btn-eco"))))
  })
  observeEvent(input$art_del_ok, {
    id <- del_target(); d <- arts()
    if (!is.null(id) && id %in% d$id) {
      f <- d$pdf[d$id == id]
      if (nzchar(f)) unlink(file.path("www", "artikel", f))
      d <- d[d$id != id, , drop = FALSE]
      if (startsWith(id, "seed")) try(cat(paste0(id, "\n"), file = REMOVED_FILE, append = TRUE), silent = TRUE)
      write_articles(d); arts(d)
      showNotification(tt("art_deleted"), type = "message")
    }
    del_target(NULL); removeModal()
  })
  
  ref_lines <- reactive({
    d <- arts(); d <- d[order(tolower(d$authors), d$year), , drop = FALSE]
    vapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      paste0(if (nzchar(r$authors)) paste0(sub("[.]$", "", r$authors), ". ") else "",
             if (nzchar(r$year)) paste0("(", r$year, "). ") else "", r$title, ". ",
             if (nzchar(r$link)) r$link else "")
    }, "")
  })
  output$art_refs <- renderUI({
    rl <- ref_lines()
    if (length(rl) == 0) return(div(class = "note", tt("art_empty")))
    div(class = "ref-list", lapply(rl, p))
  })
  output$art_pdfview <- renderUI({
    d <- arts(); d <- d[nzchar(d$pdf), , drop = FALSE]
    if (nrow(d) == 0) return(div(class = "note", tt("art_nopdf")))
    tagList(selectInput("art_pv", tt("art_pick"), choices = setNames(d$pdf, d$title), selected = isolate(input$art_pv)),
            uiOutput("art_frame"))
  })
  output$art_frame <- renderUI({
    f <- input$art_pv
    if (is.null(f) || !nzchar(f)) return(NULL)
    tags$iframe(src = paste0("pdfsumber/", f), style = "width:100%;height:560px;border:1px solid var(--border);border-radius:12px;")
  })
  output$dl_art <- downloadHandler(filename = function() "daftar_artikel.csv",
                                   content = function(file) write.csv(arts(), file, row.names = FALSE, fileEncoding = "UTF-8-BOM"))
  output$dl_refs <- downloadHandler(filename = function() "daftar_pustaka.txt",
                                    content = function(file) writeLines(ref_lines(), file, useBytes = TRUE))
  
  output$ui_sources_all <- renderUI({
    tabsetPanel(id = "src_tabs", selected = isolate(input$src_tabs) %||% "data",
                tabPanel(tt("src_tab_data"), value = "data", icon = icon("database"), br(), uiOutput("ui_sources")),
                tabPanel(tt("src_tab_art"), value = "art", icon = icon("book-open"), br(), uiOutput("ui_articles")),
                tabPanel(tt("tent_h"), value = "about", icon = icon("circle-info"), br(), uiOutput("ui_about")))
  })
  
  # ---------- TAB: Sumber Data ----------
  output$ui_sources <- renderUI({
    en <- identical(L(), "en"); ln <- function(i, e) if (en) e else i
    checks <- list(
      c(ln("Terbit di jurnal ilmiah", "Peer-reviewed journal"),
        ln("Data emisi berasal dari artikel Nature Communications (2024) yang telah melalui telaah sejawat.",
           "Emission data come from a peer-reviewed Nature Communications (2024) article.")),
      c(ln("Lembaga resmi", "Official institution"),
        ln("Data sampah berasal dari World Bank, lembaga internasional dengan kontributor data dari banyak negara.",
           "Waste data come from the World Bank, an international institution with data contributors from many countries.")),
      c(ln("Terbuka dan dapat ditelusuri", "Open and traceable"),
        ln("Setiap sumber punya DOI atau tautan resmi dan lisensi yang dicantumkan di bawah.",
           "Each source has an official DOI or link and a licence listed below.")),
      c(ln("Dapat direplikasi", "Reproducible"),
        ln("Dashboard membaca file Excel asli. Angka tidak diubah selain konversi proporsi ke persen; seluruh pengolahan ada di app.R.",
           "The dashboard reads the original Excel files. Values are not altered except converting proportions to percent; all processing is in app.R."))
    )
    cards <- lapply(DATA_SOURCES, function(ds) {
      box(width = 4, title = NULL,
          div(class = "src-card",
              h4(ds$name),
              div(span(class = if (identical(ds$status, "pending")) "badge-diff" else "badge-ok",
                       if (identical(ds$status, "pending")) tt("src_pending") else tt("src_used_badge"))),
              div(class = "m", style = "margin-top:6px;", ds$provider),
              p(ln(ds$desc_id, ds$desc_en)),
              p(strong(paste0(tt("src_license"), ": ")), ds$license),
              p(strong(paste0(tt("src_file"), ": ")), ds$file),
              p(strong(paste0(tt("src_used"), ": ")), ln(ds$used_id, ds$used_en)),
              div(lapply(ds$links, function(lk) tags$a(href = lk[2], target = "_blank", rel = "noopener", class = "btn btn-eco btn-sm", lk[1]))),
              div(style = "margin-top:8px;", strong(paste0(tt("src_cite"), ":")), div(class = "cite", ds$cite)),
              div(class = "note", tt("src_access"))))
    })
    vmap <- list(
      list(ln("Emisi karbon wisata RBA / DBA (Mt CO2)", "Tourism carbon RBA / DBA (Mt CO2)"), "Sun et al. (2024)", "Sheet 'Figure 1'"),
      list(ln("Total emisi wisata global 2009 dan 2019", "Global tourism total 2009 and 2019"), "Sun et al. (2024)", "Sheet 'Figure 2'"),
      list(ln("Pendorong emisi per negara (kt)", "Emission drivers by country (kt)"), "Sun et al. (2024)", "Sheet 'Decomposition result'"),
      list(ln("Emisi per kapita vs PDB", "Per-capita emission vs GDP"), "Sun et al. (2024)", "Sheet 'Figure 4'"),
      list(ln("Timbulan sampah (t/tahun, kg/kapita/hari)", "Waste generation (t/year, kg/capita/day)"), "World Bank (2026)", "Country dataset: 'MSW generation'"),
      list(ln("Proyeksi sampah 2022, 2030, 2040, 2050", "Waste projections 2022, 2030, 2040, 2050"), "World Bank (2026)", "Country dataset: 'MSW generation - projected ...'"),
      list(ln("Komposisi sampah (%)", "Waste composition (%)"), "World Bank (2026)", "Country dataset: 'Composition - ...'"),
      list(ln("Pengolahan sampah dan cakupan pengumpulan (%)", "Waste treatment and collection coverage (%)"), "World Bank (2026)", "Country dataset: 'Treatment...', 'Collection...'"),
      list(ln("Sistem EPR", "EPR system"), "World Bank (2026)", "Country dataset: 'Existence of EPR system'")
    )
    tot22 <- sum(W$msw_2022_t_y, na.rm = TRUE) / 1e9; tot50 <- sum(W$msw_2050_t_y, na.rm = TRUE) / 1e9
    cagr <- ((F19 / F09)^(1 / 10) - 1) * 100; top20 <- sum(RBA$share_pct, na.rm = TRUE)
    u_nat <- "https://doi.org/10.1038/s41467-024-54582-7"
    u_sd  <- "https://www.sciencedaily.com/releases/2024/12/241210114957.htm"
    u_wb  <- "https://www.worldbank.org/en/publication/what-a-waste"
    u_imp <- "https://www.imperial.ac.uk/news/articles/admin-services/enterprise/2026/global-waste-to-hit-nearly-4-billion-tonnes-a-year-by-2050-world-bank-group-report-warns/"
    d22 <- (tot22 / 2.56 - 1) * 100; d50 <- (tot50 / 3.86 - 1) * 100
    chk <- list(
      list(ln("Emisi karbon wisata global 2019", "Global tourism carbon 2019"), sprintf("%s Mt", fmt(F19)), "5.2 Gt CO2-e", TRUE, "Nature Comms (2024)", u_nat),
      list(ln("Emisi karbon wisata global 2009", "Global tourism carbon 2009"), sprintf("%s Mt", fmt(F09)), "3.7 Gt", TRUE, "UQ / ScienceDaily", u_sd),
      list(ln("Laju kenaikan 2009-2019", "Growth rate 2009-2019"), sprintf("%.2f%% / %s", cagr, ln("tahun", "year")), sprintf("3.5%% / %s", ln("tahun", "year")), TRUE, "Nature Comms (2024)", u_nat),
      list(ln("Porsi 20 negara emitor terbesar (RBA)", "Share of top-20 emitters (RBA)"), sprintf("%.1f%%", top20), ln("sekitar tiga perempat", "about three-quarters"), TRUE, "Nature Comms (2024)", u_nat),
      list(ln("Jumlah negara/wilayah data sampah", "Countries/economies in waste data"), as.character(nrow(WASTE)), "217", TRUE, "World Bank", u_wb),
      list(ln("Total sampah dunia 2022", "Global waste 2022"), sprintf("%.2f %s", tot22, ln("miliar ton", "bn t")), sprintf("2.56 %s", ln("miliar ton", "bn t")), abs(d22) <= 3, "Imperial / World Bank", u_imp),
      list(ln("Total sampah dunia 2050", "Global waste 2050"), sprintf("%.2f %s", tot50, ln("miliar ton", "bn t")), sprintf("3.86 %s", ln("miliar ton", "bn t")), abs(d50) <= 3, "Imperial / World Bank", u_imp)
    )
    diffs <- c(`5` = d22, `6` = d50)
    eeio_note <- ln(
      "Metode EEIO (Environmentally Extended Input-Output): Emisi karbon wisata dihitung menggunakan model input-output yang diperluas secara lingkungan (EEIO). Model ini melacak aliran barang dan jasa melalui seluruh rantai pasok ekonomi dan mengalikan dengan intensitas emisi karbon di setiap sektor. Ini memungkinkan estimasi 'jejak karbon' pariwisata yang lebih lengkap daripada hanya menghitung emisi langsung (misalnya, dari pesawat saja), karena juga mencakup emisi dari makanan, akomodasi, belanja, dll. Data dikumpulkan untuk 175 negara, 2009 dan 2019.",
      "EEIO Method (Environmentally Extended Input-Output): Tourism carbon emissions are estimated using an Environmentally Extended Input-Output (EEIO) model. This model traces flows of goods and services through entire economic supply chains and multiplies them by carbon intensity coefficients per sector. This enables a more complete 'carbon footprint' estimate for tourism than counting only direct emissions (e.g., flights alone), as it also covers emissions from food, accommodation, shopping, etc. Data were compiled for 175 countries, 2009 and 2019."
    )
    tagList(
      fluidRow(box(width = 12, title = ln("Tentang Metode EEIO", "About the EEIO Method"),
                   div(class = "txt", p(eeio_note)))),
      fluidRow(box(width = 12, title = tt("src_why_t"),
                   div(class = "opp-grid", lapply(checks, function(cx) div(class = "opp-card", h4(cx[1]), p(cx[2])))))),
      fluidRow(cards),
      fluidRow(box(width = 12, title = tt("src_map_t"),
                   div(style = "overflow-x:auto;",
                       tags$table(class = "tbl",
                                  tags$thead(tags$tr(tags$th(tt("src_var")), tags$th(tt("src_src")), tags$th(tt("src_loc")))),
                                  tags$tbody(lapply(vmap, function(v) tags$tr(tags$td(v[[1]]), tags$td(v[[2]]), tags$td(v[[3]])))))))),
      fluidRow(box(width = 12, title = tt("src_chk_t"),
                   div(style = "overflow-x:auto;",
                       tags$table(class = "tbl",
                                  tags$thead(tags$tr(lapply(c("src_ind", "src_dash", "src_pub", "src_status", "src_ref"), function(k) tags$th(tt(k))))),
                                  tags$tbody(lapply(chk, function(r) {
                                    ok <- r[[4]]
                                    lab <- if (ok) tt("ok_l") else sprintf("%s (%+.0f%%)", tt("diff_l"), if (grepl("2022", r[[1]])) d22 else d50)
                                    tags$tr(tags$td(r[[1]]), tags$td(r[[2]]), tags$td(r[[3]]),
                                            tags$td(span(class = if (ok) "badge-ok" else "badge-diff", lab)),
                                            tags$td(tags$a(href = r[[6]], target = "_blank", rel = "noopener", r[[5]])))
                                  })))),
                   div(class = "note", style = "margin-top:10px;",
                       ln("Selisih pada total sampah dunia belum dapat kami pastikan penyebabnya. Angka dashboard adalah penjumlahan kolom 'MSW generation - projected 2022 / 2050 (t/year)' dari 217 negara pada sheet Country dataset. Sebaiknya selisih ini dicantumkan di laporan dan dicek pada bab metodologi laporan World Bank.",
                          "We could not confirm the cause of the difference in global waste totals. The dashboard figure is the sum of the column 'MSW generation - projected 2022 / 2050 (t/year)' across 217 countries in the Country dataset sheet. Please state this difference in your report and check the methodology chapter of the World Bank report."))))
    )
  })
  
  # ---------- TAB: Tentang ----------
  output$ui_about <- renderUI({
    fluidRow(
      box(width = 12, title = tt("about_h"),
          div(class = "txt", p(tt("about_1")), p(strong(tt("about_2"))), p(tt("about_5")), p(class = "note", tt("about_4")))))
  })
}

shinyApp(ui, server)
