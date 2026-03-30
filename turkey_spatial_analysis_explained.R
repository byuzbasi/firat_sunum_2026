# ============================================================
# REAL DATA SPATIAL ANALYSIS FOR TURKEY PROVINCES
# OLS -> GLOBAL MORAN -> LISA -> GWR -> RESIDUAL MORAN COMPARISON
# ============================================================

# ------------------------------------------------------------
# 1) PACKAGE SETUP
# ------------------------------------------------------------
required_pkgs <- c(
  "dplyr", "sf", "sp", "spdep", "GWmodel",
  "ggplot2", "leaflet", "readr", "remotes", "TRmaps", "tibble"
)

to_install <- required_pkgs[!sapply(required_pkgs, requireNamespace, quietly = TRUE)]

if (length(to_install) > 0) {
  install.packages(setdiff(to_install, "TRmaps"))
}

if (!requireNamespace("TRmaps", quietly = TRUE)) {
  remotes::install_github("htastan/TRmaps")
}

library(dplyr)
library(sf)
library(sp)
library(spdep)
library(GWmodel)
library(ggplot2)
library(leaflet)
library(readr)
library(remotes)
library(TRmaps)
library(tibble)

options(scipen = 999)

# ------------------------------------------------------------
# 2) CREATE THE REAL DATA SET
# ------------------------------------------------------------
df <- tribble(
  ~Province, ~Number_of_Case, ~area, ~population, ~region, ~latitude, ~longitude,
  "Adana",241,13844,2237940,"Akdeniz",37,35.321333,
  "Adiyaman",32,7337,626465,"Guney Dogu Anadolu",37.764751,38.278561,
  "Afyonkarahisar",18,14016,729483,"Ege",38.750714,30.556692,
  "Agri",31,11099,536199,"Dogu Anadolu",39.626922,43.021596,
  "Aksaray",5,7659,416367,"Ic Anadolu",38.36869,34.03698,
  "Amasya",38,5628,337800,"Karadeniz",40.64991,35.83532,
  "Ankara",860,25632,5639076,"Ic Anadolu",39.92077,32.85411,
  "Antalya",102,20177,2511700,"Akdeniz",36.88414,30.70563,
  "Ardahan",5,4934,97319,"Dogu Anadolu",41.110481,42.702171,
  "Artvin",20,7393,170875,"Karadeniz",41.18277,41.818292,
  "Aydin",20,8116,1110972,"Ege",37.856041,27.841631,
  "Balikesir",106,14583,1228620,"Marmara",39.648369,27.88261,
  "Bartin",9,2330,198249,"Karadeniz",41.581051,32.460979,
  "Batman",9,4477,608659,"Guney Dogu Anadolu",37.881168,41.13509,
  "Bayburt",23,3746,84843,"Karadeniz",40.255169,40.22488,
  "Bilecik",16,4179,219427,"Marmara",40.056656,30.066524,
  "Bingol",10,8004,279812,"Dogu Anadolu",39.062635,40.76961,
  "Bitlis",22,8294,348115,"Dogu Anadolu",38.393799,42.12318,
  "Bolu",19,8313,316126,"Karadeniz",40.575977,31.578809,
  "Burdur",3,7175,270796,"Akdeniz",37.461267,30.066524,
  "Bursa",259,10813,3056120,"Marmara",40.266864,29.063448,
  "Canakkale",30,9817,542157,"Marmara",40.155312,26.41416,
  "Cankiri",25,7542,195789,"Ic Anadolu",40.601343,33.613421,
  "Corum",35,12428,530864,"Karadeniz",40.550556,34.955556,
  "Denizli",86,12134,1037208,"Ege",37.77652,29.08639,
  "Diyarbakir",46,15168,1756353,"Guney Dogu Anadolu",37.91441,40.230629,
  "Duzce",32,2492,392166,"Karadeniz",40.843849,31.15654,
  "Edirne",91,6145,413903,"Marmara",41.681808,26.562269,
  "Elazig",12,9383,591098,"Dogu Anadolu",38.680969,39.226398,
  "Erzincan",15,11815,234747,"Dogu Anadolu",39.75,39.5,
  "Erzurum",78,25006,762062,"Dogu Anadolu",39.9,41.27,
  "Eskisehir",118,13960,887475,"Ic Anadolu",39.776667,30.520556,
  "Gaziantep",49,6803,2069364,"Guney Dogu Anadolu",37.06622,37.38332,
  "Giresun",73,7025,448400,"Karadeniz",40.912811,38.38953,
  "Gumushane",12,6668,164521,"Karadeniz",40.438588,39.508556,
  "Hakkari",2,7095,280991,"Dogu Anadolu",37.583333,43.733333,
  "Hatay",32,5524,1628894,"Akdeniz",36.401849,36.34981,
  "Igdir",26,3664,199442,"Dogu Anadolu",39.887984,44.004836,
  "Isparta",289,8946,444914,"Akdeniz",37.764771,30.556561,
  "Istanbul",12231,5461,15519267,"Marmara",41.00527,28.97696,
  "Izmir",1105,11891,4367251,"Ege",38.41885,27.12872,
  "Kahramanmaras",28,14520,1154102,"Akdeniz",37.585831,36.937149,
  "Karabuk",20,4142,248458,"Karadeniz",41.2061,32.62035,
  "Karaman",14,8678,253279,"Ic Anadolu",37.17593,33.228748,
  "Kars",18,10193,285410,"Dogu Anadolu",40.616667,43.1,
  "Kastamonu",26,13064,379405,"Karadeniz",41.38871,33.78273,
  "Kayseri",130,16970,1407409,"Ic Anadolu",38.73122,35.478729,
  "Kirikkale",23,4791,283017,"Ic Anadolu",39.846821,33.515251,
  "Kirklareli",49,6459,361836,"Marmara",41.733333,27.216667,
  "Kirsehir",7,6584,242938,"Ic Anadolu",39.14249,34.17091,
  "Kilis",17,1412,142490,"Guney Dogu Anadolu",36.718399,37.12122,
  "Kocaeli",500,3397,1953035,"Marmara",40.85327,29.88152,
  "Konya",601,40838,2232374,"Ic Anadolu",37.866667,32.483333,
  "Kutahya",5,11634,579257,"Ege",39.416667,29.983333,
  "Malatya",66,12259,800165,"Dogu Anadolu",38.35519,38.30946,
  "Manisa",100,13339,1440611,"Ege",38.619099,27.428921,
  "Mardin",51,8780,838778,"Guney Dogu Anadolu",37.321163,40.724477,
  "Mersin",17,16010,1840425,"Akdeniz",36.8,34.633333,
  "Mugla",46,12654,983142,"Ege",37.215278,28.363611,
  "Mus",14,8650,408809,"Dogu Anadolu",38.946189,41.753893,
  "Nevsehir",27,5485,303010,"Ic Anadolu",38.69394,34.685651,
  "Nigde",12,7234,362861,"Ic Anadolu",37.966667,34.683333,
  "Ordu",88,5861,754198,"Karadeniz",40.983879,37.876411,
  "Osmaniye",47,3320,538759,"Akdeniz",37.213026,36.176261,
  "Rize",101,3835,343212,"Karadeniz",41.02005,40.523449,
  "Sakarya",337,4824,1029650,"Marmara",40.693997,30.435763,
  "Samsun",167,9725,1348542,"Karadeniz",41.292782,36.33128,
  "Siirt",44,5717,330280,"Guney Dogu Anadolu",37.933333,41.95,
  "Sinop",35,5717,218243,"Karadeniz",42.02314,35.153069,
  "Sivas",80,28164,638956,"Ic Anadolu",39.747662,37.017879,
  "Sanliurfa",18,19242,2073614,"Guney Dogu Anadolu",37.159149,38.796909,
  "Sirnak",9,7078,529615,"Guney Dogu Anadolu",37.418748,42.491834,
  "Tekirdag",121,6190,1055412,"Marmara",40.983333,27.516667,
  "Tokat",90,10042,612747,"Karadeniz",40.316667,36.55,
  "Trabzon",87,4628,808974,"Karadeniz",41.00145,39.7178,
  "Tunceli",6,7582,84660,"Dogu Anadolu",39.307355,39.438778,
  "Usak",40,5555,370509,"Ege",38.682301,29.40819,
  "Van",24,20921,1136757,"Dogu Anadolu",38.48914,43.40889,
  "Yalova",64,798,270976,"Marmara",40.65,29.266667,
  "Yozgat",15,13690,421200,"Ic Anadolu",39.818081,34.81469,
  "Zonguldak",197,3342,596053,"Karadeniz",41.456409,31.798731
)

# ------------------------------------------------------------
# 3) DERIVE ANALYSIS VARIABLES
# ------------------------------------------------------------
df <- df %>%
  mutate(
    case_rate = 100000 * Number_of_Case / population,
    pop_density = population / area,
    log_population = log(population),
    log_density = log(pop_density)
  )

# ------------------------------------------------------------
# 4) LOAD TRMAPS AND PREPARE JOIN KEY
# ------------------------------------------------------------
data("tr_nuts3", package = "TRmaps")
tr_nuts3$label_name <- tr_nuts3$name_tr

df <- df %>%
  mutate(
    Province_tr = recode(
      Province,
      "Adiyaman" = "Adıyaman",
      "Agri" = "Ağrı",
      "Aydin" = "Aydın",
      "Balikesir" = "Balıkesir",
      "Bartin" = "Bartın",
      "Bingol" = "Bingöl",
      "Canakkale" = "Çanakkale",
      "Cankiri" = "Çankırı",
      "Corum" = "Çorum",
      "Diyarbakir" = "Diyarbakır",
      "Duzce" = "Düzce",
      "Elazig" = "Elazığ",
      "Eskisehir" = "Eskişehir",
      "Gumushane" = "Gümüşhane",
      "Igdir" = "Iğdır",
      "Istanbul" = "İstanbul",
      "Izmir" = "İzmir",
      "Kahramanmaras" = "Kahramanmaraş",
      "Karabuk" = "Karabük",
      "Kirikkale" = "Kırıkkale",
      "Kirklareli" = "Kırklareli",
      "Kirsehir" = "Kırşehir",
      "Kutahya" = "Kütahya",
      "Mugla" = "Muğla",
      "Mus" = "Muş",
      "Nevsehir" = "Nevşehir",
      "Nigde" = "Niğde",
      "Sanliurfa" = "Şanlıurfa",
      "Sirnak" = "Şırnak",
      "Tekirdag" = "Tekirdağ",
      "Usak" = "Uşak",
      .default = Province
    )
  )

# ------------------------------------------------------------
# 5) JOIN REAL DATA TO THE TURKEY MAP
# ------------------------------------------------------------
tr_sf <- tr_nuts3 %>%
  left_join(df, by = c("label_name" = "Province_tr"))

# ------------------------------------------------------------
# 6) VALIDATION CHECKS
# ------------------------------------------------------------
cat("\n====================\n")
cat("JOIN VALIDATION\n")
cat("====================\n")
print(tr_sf %>% st_drop_geometry() %>% select(label_name, Number_of_Case, population) %>% head())

missing_rows <- tr_sf %>%
  st_drop_geometry() %>%
  filter(is.na(Number_of_Case)) %>%
  select(label_name)

cat("\nNumber of unmatched provinces:", nrow(missing_rows), "\n")
if (nrow(missing_rows) > 0) {
  print(missing_rows)
  stop("There are unmatched provinces after the join. Fix province names first.")
}

# ------------------------------------------------------------
# 7) BASIC THEMATIC MAPS
# ------------------------------------------------------------
p_case_rate <- ggplot(tr_sf) +
  geom_sf(aes(fill = case_rate), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c() +
  labs(title = "Province-level Case Rate (per 100,000)", fill = "Rate") +
  theme_void()

p_density <- ggplot(tr_sf) +
  geom_sf(aes(fill = log_density), color = "white", linewidth = 0.1) +
  scale_fill_viridis_c() +
  labs(title = "Log Population Density", fill = "log density") +
  theme_void()

print(p_case_rate)
print(p_density)

# ------------------------------------------------------------
# 8) OLS MODEL
# ------------------------------------------------------------
ols_fit <- lm(case_rate ~ log_population + log_density, data = st_drop_geometry(tr_sf))

cat("\n====================\n")
cat("OLS SUMMARY\n")
cat("====================\n")
print(summary(ols_fit))

tr_sf$ols_resid <- resid(ols_fit)
tr_sf$ols_fitted <- fitted(ols_fit)

p_ols_resid <- ggplot(tr_sf) +
  geom_sf(aes(fill = ols_resid), color = "white", linewidth = 0.1) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red") +
  labs(title = "OLS Residual Map", fill = "Residual") +
  theme_void()

print(p_ols_resid)

# ------------------------------------------------------------
# 9) NEIGHBOR STRUCTURE AND GLOBAL MORAN'S I
# ------------------------------------------------------------
nb <- poly2nb(tr_sf)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

cat("\n====================\n")
cat("GLOBAL MORAN'S I FOR OLS RESIDUALS\n")
cat("====================\n")
moran_ols <- moran.test(tr_sf$ols_resid, lw, zero.policy = TRUE)
print(moran_ols)

moran.plot(tr_sf$ols_resid, lw, labels = FALSE, pch = 19, cex = 0.7, zero.policy = TRUE)

# ------------------------------------------------------------
# 10) LISA ANALYSIS (LOCAL MORAN)
# ------------------------------------------------------------
lisa <- localmoran(tr_sf$ols_resid, lw, zero.policy = TRUE)
lisa_df <- as.data.frame(lisa)

tr_sf$lisa_I <- lisa_df[[1]]
tr_sf$lisa_z <- lisa_df[[4]]
tr_sf$lisa_p <- lisa_df[[5]]

z_resid <- scale(tr_sf$ols_resid)[, 1]
lag_resid <- lag.listw(lw, z_resid, zero.policy = TRUE)

tr_sf$lisa_cluster <- "Not significant"
sig <- tr_sf$lisa_p < 0.05

tr_sf$lisa_cluster[sig & z_resid > 0 & lag_resid > 0] <- "High-High"
tr_sf$lisa_cluster[sig & z_resid < 0 & lag_resid < 0] <- "Low-Low"
tr_sf$lisa_cluster[sig & z_resid > 0 & lag_resid < 0] <- "High-Low"
tr_sf$lisa_cluster[sig & z_resid < 0 & lag_resid > 0] <- "Low-High"

p_lisa <- ggplot(tr_sf) +
  geom_sf(aes(fill = lisa_cluster), color = "white", linewidth = 0.1) +
  scale_fill_manual(values = c(
    "High-High" = "#b2182b",
    "Low-Low" = "#2166ac",
    "High-Low" = "#ef8a62",
    "Low-High" = "#67a9cf",
    "Not significant" = "grey85"
  )) +
  labs(title = "LISA Cluster Map (OLS Residuals)", fill = "Cluster") +
  theme_void()

print(p_lisa)

# ------------------------------------------------------------
# 11) GWR MODEL
# ------------------------------------------------------------
tr_gwr <- st_transform(tr_sf, 3857)
tr_sp <- as(tr_gwr, "Spatial")

gwr_form <- case_rate ~ log_population + log_density

cat("\n====================\n")
cat("BANDWIDTH SELECTION\n")
cat("====================\n")
bw <- bw.gwr(
  formula = gwr_form,
  data = tr_sp,
  adaptive = TRUE
)
print(bw)

cat("\n====================\n")
cat("GWR FIT\n")
cat("====================\n")
gwr_fit <- gwr.basic(
  formula = gwr_form,
  data = tr_sp,
  bw = bw,
  adaptive = TRUE
)

print(gwr_fit$GW.diagnostic)

tr_gwr$gwr_logpop  <- gwr_fit$SDF@data[["log_population"]]
tr_gwr$gwr_logdens <- gwr_fit$SDF@data[["log_density"]]

p_gwr_coef <- ggplot(tr_gwr) +
  geom_sf(aes(fill = gwr_logdens), color = "white", linewidth = 0.1) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red") +
  labs(title = "GWR Local Coefficient Map: log_density", fill = "Coef") +
  theme_void()

print(p_gwr_coef)

# ------------------------------------------------------------
# 12) GWR RESIDUALS
# ------------------------------------------------------------
gwr_cols <- names(gwr_fit$SDF@data)
res_col  <- gwr_cols[grepl("residual", gwr_cols, ignore.case = TRUE)][1]
pred_col <- gwr_cols[grepl("yhat|pred", gwr_cols, ignore.case = TRUE)][1]

if (!is.na(res_col) && length(res_col) > 0) {
  tr_gwr$gwr_resid <- gwr_fit$SDF@data[[res_col]]
} else if (!is.na(pred_col) && length(pred_col) > 0) {
  tr_gwr$gwr_resid <- tr_gwr$case_rate - gwr_fit$SDF@data[[pred_col]]
} else {
  stop("GWR residual column could not be identified.")
}

# ------------------------------------------------------------
# 13) GLOBAL MORAN'S I FOR GWR RESIDUALS
# ------------------------------------------------------------
moran_gwr <- moran.test(tr_gwr$gwr_resid, lw, zero.policy = TRUE)

cat("\n====================\n")
cat("GLOBAL MORAN'S I FOR GWR RESIDUALS\n")
cat("====================\n")
print(moran_gwr)

# ------------------------------------------------------------
# 14) OLS vs GWR RESIDUAL MORAN COMPARISON
# ------------------------------------------------------------
moran_compare <- data.frame(
  Model = c("OLS residuals", "GWR residuals"),
  Moran_I = c(unname(moran_ols$estimate[1]), unname(moran_gwr$estimate[1])),
  p_value = c(moran_ols$p.value, moran_gwr$p.value)
)

cat("\n====================\n")
cat("OLS vs GWR RESIDUAL MORAN COMPARISON\n")
cat("====================\n")
print(moran_compare)

p_compare <- ggplot(moran_compare, aes(x = Model, y = Moran_I, fill = Model)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = round(Moran_I, 4)), vjust = -0.5, size = 6) +
  labs(
    title = "Residual Global Moran's I: OLS vs GWR",
    y = "Moran's I",
    x = NULL
  ) +
  theme_minimal(base_size = 16)

print(p_compare)

# ------------------------------------------------------------
# 15) INTERPRETATION GUIDE
# ------------------------------------------------------------
cat("\n====================\n")
cat("INTERPRETATION GUIDE\n")
cat("====================\n")
cat(
  "- If OLS residual Moran's I is significant, OLS leaves spatial dependence unexplained.\n",
  "- If GWR residual Moran's I is smaller, GWR captures spatial heterogeneity better.\n",
  "- If GWR residual Moran's I becomes non-significant, spatial dependence is largely explained.\n",
  sep = ""
)

# ------------------------------------------------------------
# 16) OPTIONAL INTERACTIVE MAP
# ------------------------------------------------------------
 tr_leaf <- st_transform(tr_sf, 4326)
 pal <- colorNumeric("viridis", domain = tr_leaf$case_rate)

 leaflet(tr_leaf) |>
   addProviderTiles(providers$CartoDB.Positron) |>
   addPolygons(
     fillColor = ~pal(case_rate),
     color = "white",
     weight = 1,
     fillOpacity = 0.85,
     label = ~label_name,
     popup = ~paste0(
       "<b>Province:</b> ", label_name, "<br>",
       "<b>Case rate:</b> ", round(case_rate, 2), "<br>",
       "<b>Population:</b> ", population, "<br>",
       "<b>Density:</b> ", round(pop_density, 2)
     )
   ) |>
   addLegend(
     pal = pal,
     values = ~case_rate,
     title = "Case Rate",
     position = "bottomright"
   )

# ============================================================
# END OF SCRIPT
# ============================================================
