
rm(list=ls())
library(ggplot2)
library(dplyr)
library(visdat)
library(sf)
library(ggspatial)
library(tidygeocoder)
library(geosphere)
library(viridis)
library(stringr)
library(tidyr)
library(purrr)
library(pls)
library(leaps)
library(broom)
library(glmnet)
library(lars)
library(corrplot)
library(caret)
library(mgcv)

# functions --------------------------------------------------------------------
MAE <- function(y, y_fit) {
  mean(abs(y - y_fit))
}

mod_contingenza_singola <- function(dati, target_col, pred_col) {
  if (is.character(target_col)) {
    target_name <- target_col
    target_data <- dati[[target_col]]
  } else {
    target_name <- deparse(substitute(target_col))
    target_data <- target_col
  }
  
  if (is.character(pred_col)) {
    pred_name <- pred_col
    pred_data <- dati[[pred_col]]
  } else {
    pred_name <- deparse(substitute(pred_col))
    pred_data <- pred_col
  }
  
  complete_cases <- complete.cases(pred_data, target_data)
  x <- pred_data[complete_cases]  # predictor
  y <- target_data[complete_cases]  # to predict
  
  tab_contingenza <- table(x, y)
  cat("contingency table:\n")
  print(tab_contingenza)
  cat("\n")
  
  levels_x <- rownames(tab_contingenza)
  levels_y <- colnames(tab_contingenza)
  
  best_pred <- character(length(levels_x))
  names(best_pred) <- levels_x
  
  mat_prob <- matrix(0,  # cond prob
                     nrow = nrow(tab_contingenza), 
                     ncol = ncol(tab_contingenza))
  rownames(mat_prob) <- levels_x
  colnames(mat_prob) <- levels_y
  
  for (i in seq_along(levels_x)) {
    curr_lev <- levels_x[i]
    freq <- tab_contingenza[curr_lev, ]  # freq for current level
    tot_freq <- sum(freq)
    
    if (tot_freq > 0) {
      mat_prob[i, ] <- as.numeric(freq) / tot_freq
      piu_probabile <- names(which.max(freq))
      best_pred[curr_lev] <- piu_probabile
    }
  }
  
  cat("conditional probabilities P(y|x):\n")
  print(round(mat_prob, 3))
  cat("\n")
  
  fun_previsione <- function(new_data, prob_restituita = FALSE) {
    if (is.character(pred_col)) {
      new_x <- new_data[[pred_col]]
    } else {
      new_x <- new_data[[pred_name]]
    }
    
    if (prob_restituita) {
      risultato <- mat_prob[as.character(new_x), , drop = FALSE]
    } else {
      risultato <- best_pred[as.character(new_x)]
    }
    
    return(risultato)
  }
  
  pred_training <- fun_previsione(dati[complete_cases, ])
  acc <- mean(pred_training == y, na.rm = TRUE)
  cat("accuracy:", round(acc, 3), "\n\n")
  
  return(list(
    predici = fun_previsione,
    matrice_probabilita = mat_prob,
    predizioni_migliori = best_pred,
    accuratezza = acc,
    tabella_contingenza = tab_contingenza
  ))
}

coef.regsubsets <- function(object, id, data){ 
  form <- as.formula(object[["call"]][[2]])
  s <- summary(object)
  y <- model.response(model.frame(form, data))
  X <- model.matrix(form, data)
  xvars <- names(which(s$which[id, ]))
  Xvars <- X[, xvars]
  beta_hat <- c(solve(crossprod(Xvars), crossprod(Xvars, y)))
  names(beta_hat) <- xvars
  beta_hat
}

predict.regsubsets <- function(object, data, newdata, id, ...) {
  form <- as.formula(object[["call"]][[2]])
  X <- model.matrix(form, newdata)
  beta_hat <- coef(object, id = id, data)
  xvars <- names(beta_hat)
  pred_mat <- X[, xvars] %*% beta_hat
  pred <- as.numeric(pred_mat)
  names(pred) <- rownames(X)
  pred
}

# ------------------------------------------------------------------------------

setwd("C:/Users/hp/Desktop/data challenge")
train <- read.csv("training.csv", header = T, stringsAsFactors = TRUE)
test <- read.csv("test.csv", header = T, stringsAsFactors = TRUE)
test$selling_price <- NA

data <- rbind(train, test)
length(unique(train$ID)) == nrow(train)
length(unique(test$ID)) == nrow(test)
data <- subset(data, select = -ID)

str(data)
skimr::skim(data)
summary(data)

# the response variable: selling_price -----------------------------------------
summary(train$selling_price)
#par(mfrow=c(1,2))
png("distr_prezzi.png", width = 10, height = 4, units = "in", res = 300)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
color_purple <- adjustcolor("#CC79A7", alpha.f = 0.8)
hist(train$selling_price, breaks = 50, xlab="Prezzo di vendita (€)", 
     main="", 
     col=color_purple, border = "white") # right-skewed
hist(log(train$selling_price/train$square_meters), breaks = 50, 
     xlab="log(Prezzo di vendita/m²)", 
     main="", 
     col=color_purple,
     border = "white") # approximately normal
par(mfrow=c(1,1)) 
dev.off()
boxplot(train$selling_price, col = "#80cdc1", main = "Boxplot of Selling Price",
        ylab = "Selling Price")

# imputations
## availability ----------------------------------------------------------------
table(data$availability, useNA = "always")
data$availability <- ifelse(is.na(data$availability), 0, 1)

## zone ------------------------------------------------------------------------
table(data$zone, useNA = "ifany")
data[which(is.na(data$zone)), ]

data %>%
  filter(!is.na(zone)) %>%
  filter (
    square_meters >= 90 & square_meters <= 110, 
    selling_price >= 450000 & selling_price <= 550000,
    conditions == "excellent / refurbished",
  ) %>%
  count(zone, sort = TRUE)

data$zone[is.na(data$zone)] <- "città studi"

loc.poly<-st_read("comune-di-milano-2023.shp",quiet=TRUE) 
ggplot(data = st_boundary(loc.poly)) + 
  geom_sf()
loc.poly  

unique_zones <- sort(unique(data$zone))

# spatial grouping for exploratory analysis
data <- data %>%
  mutate(zone_omi = case_when(
    zone == "affori" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "amendola - buonarroti" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "arco della pace" ~ "PARCO SEMPIONE, ARCO DELLA PACE, CORSO MAGENTA",
    zone == "arena" ~ "PARCO SEMPIONE, ARCO DELLA PACE, CORSO MAGENTA",
    zone == "argonne - corsica" ~ "PIOLA, ARGONNE, CORSICA",
    zone == "ascanio sforza" ~ "SOLARI, P.TA GENOVA, ASCANIO SFORZA",
    zone == "baggio" ~ "BAGGIO, Q. ROMANO, MUGGIANO",
    zone == "bande nere" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "barona" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "bicocca" ~ "SARCA, BICOCCA",
    zone == "bignami - ponale" ~ "NIGUARDA, BIGNAMI, PARCO NORD",
    zone == "bisceglie" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "bocconi" ~ "TABACCHI, SARFATTI, CREMA",
    zone == "bologna - sulmona" ~ "TITO LIVIO, TERTULLIANO, LONGANESI",
    zone == "borgogna - largo augusto" ~ "VENEZIA, PORTA VITTORIA, PORTA ROMANA",
    zone == "bovisa" ~ "BOVISA, BAUSAN, IMBONATI",
    zone == "bovisasca" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "brera" ~ "CENTRO STORICO - BRERA",
    zone == "bruzzano" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "buenos aires" ~ "PISANI, BUENOS AIRES, REGINA GIOVANNA",
    zone == "ca' granda" ~ "NIGUARDA, BIGNAMI, PARCO NORD",
    zone == "cadore" ~ "LIBIA, ,XXII MARZO, INDIPENDENZA",
    zone == "cadorna - castello" ~ "CENTRO STORICO -SANT`AMBROGIO, CADORNA, VIA DANTE",
    zone == "cantalupa - san paolo" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "carrobbio" ~ "CENTRO STORICO -UNIVERSITA STATALE, SAN LORENZO",
    zone == "cascina dei pomi" ~ "GALLARATESE, LAMPUGNANO, P. TRENNO, BONOLA",
    zone == "cascina gobba" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "cascina merlata - musocco" ~ "MUSOCCO, CERTOSA, EXPO, C.NA MERLATA",
    zone == "casoretto" ~ "PIOLA, ARGONNE, CORSICA",
    zone == "cenisio" ~ "CENISIO, FARINI, SARPI",
    zone == "centrale" ~ "STAZIONE CENTRALE VIALE STELVIO",
    zone == "cermenate - abbiategrasso" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "certosa" ~ "MUSOCCO, CERTOSA, EXPO, C.NA MERLATA",
    zone == "chiesa rossa" ~ "MAROCCHETTI, VIGENTINO, CHIESA ROSSA",
    zone == "cimiano" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "città studi" ~ "PIOLA, ARGONNE, CORSICA",
    zone == "city life" ~ "CITY LIFE",
    zone == "comasina" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "corso genova" ~ "PORTA TICINESE, PORTA GENOVA, VIA SAN VITTORE",
    zone == "corso san gottardo" ~ "PORTA TICINESE, PORTA GENOVA, VIA SAN VITTORE",
    zone == "corso magenta" ~ "PARCO SEMPIONE, ARCO DELLA PACE, CORSO MAGENTA",
    zone == "corvetto" ~ "ORTLES, SPADOLINI, BAZZI",
    zone == "crescenzago" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "de angeli" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "dergano" ~ "BOVISA, BAUSAN, IMBONATI",
    zone == "dezza" ~ "SEGESTA, ARETUSA, VESPRI SICILIANI",
    zone == "duomo" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "famagosta" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "farini" ~ "CENISIO, FARINI, SARPI",
    zone == "figino" ~ "BAGGIO, Q. ROMANO, MUGGIANO",
    zone == "frua" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "gallaratese" ~ "GALLARATESE, LAMPUGNANO, P. TRENNO, BONOLA",
    zone == "gambara" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "garibaldi - corso como" ~ "PORTA NUOVA",
    zone == "ghisolfa - mac mahon" ~ "CENISIO, FARINI, SARPI",
    zone == "giambellino" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "gorla" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "gratosoglio" ~ "MISSAGLIA, GRATOSOGLIO",
    zone == "greco - segnano" ~ "SARCA, BICOCCA",
    zone == "guastalla" ~ "CENTRO STORICO -UNIVERSITA STATALE, SAN LORENZO",
    zone == "indipendenza" ~ "LIBIA, ,XXII MARZO, INDIPENDENZA",
    zone == "inganni" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "isola" ~ "PORTA NUOVA",
    zone == "istria" ~ "NIGUARDA, BIGNAMI, PARCO NORD",
    zone == "lambrate" ~ "LAMBRATE, RUBATTINO, ROMBON",
    zone == "lanza" ~ "CENTRO STORICO - BRERA",
    zone == "lodi - brenta" ~ "PORTA VIGENTINA, PORTA ROMANA",
    zone == "lorenteggio" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "largo caioroli 2" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "maggiolina" ~ "MAGGIOLINA, PARCO TROTTER, LEONCAVALLO",
    zone == "martini - insubria" ~ "LIBIA, ,XXII MARZO, INDIPENDENZA",
    zone == "melchiorre gioia" ~ "STAZIONE CENTRALE VIALE STELVIO",
    zone == "missori" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "molise - cuoco" ~ "TITO LIVIO, TERTULLIANO, LONGANESI",
    zone == "monte rosa - lotto" ~ "SEGESTA, ARETUSA, VESPRI SICILIANI",
    zone == "monte stella" ~ "IPPODROMO, CAPRILLI, MONTE STELLA",
    zone == "montenero" ~ "PORTA VIGENTINA, PORTA ROMANA",
    zone == "morgagni" ~ "PISANI, BUENOS AIRES, REGINA GIOVANNA",
    zone == "moscova" ~ "TURATI, MOSCOVA, CORSO VENEZIA",
    zone == "muggiano" ~ "BAGGIO, Q. ROMANO, MUGGIANO",
    zone == "navigli - darsena" ~ "SOLARI, P.TA GENOVA, ASCANIO SFORZA",
    zone == "niguarda" ~ "NIGUARDA, BIGNAMI, PARCO NORD",
    zone == "ortica" ~ "FORLANINI, MECENATE, ORTOMERCATO, SANTA GIULIA",
    zone == "pagano" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "palestro" ~ "TURATI, MOSCOVA, CORSO VENEZIA",
    zone == "paolo sarpi" ~ "CENISIO, FARINI, SARPI",
    zone == "parco lambro" ~ "PARCO LAMBRO, FELTRE, UDINE",
    zone == "parco trotter" ~ "MAGGIOLINA, PARCO TROTTER, LEONCAVALLO",
    zone == "pasteur" ~ "PISANI, BUENOS AIRES, REGINA GIOVANNA",
    zone == "pezzotti - meda" ~ "TABACCHI, SARFATTI, CREMA",
    zone == "piave - tricolore" ~ "VENEZIA, PORTA VITTORIA, PORTA ROMANA",
    zone == "piazza napoli" ~ "SOLARI, P.TA GENOVA, ASCANIO SFORZA",
    zone == "piazzale siena" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "plebisciti - susa" ~ "VENEZIA, PORTA VITTORIA, PORTA ROMANA",
    zone == "ponte lambro" ~ "RONCHETTO, CHIARAVALLE, RIPAMONTI",
    zone == "ponte nuovo" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "porta nuova" ~ "PORTA NUOVA",
    zone == "porta romana - medaglie d'oro" ~ "PORTA VIGENTINA, PORTA ROMANA",
    zone == "porta venezia" ~ "TURATI, MOSCOVA, CORSO VENEZIA",
    zone == "porta vittoria" ~ "VENEZIA, PORTA VITTORIA, PORTA ROMANA",
    zone == "portello - parco vittoria" ~ "MUSOCCO, CERTOSA, EXPO, C.NA MERLATA",
    zone == "prato centenaro" ~ "NIGUARDA, BIGNAMI, PARCO NORD",
    zone == "precotto" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "primaticcio" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "qt8" ~ "IPPODROMO, CAPRILLI, MONTE STELLA",
    zone == "quadrilatero della moda" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "quadronno - crocetta" ~ "PORTA VIGENTINA, PORTA ROMANA",
    zone == "quartiere adriano" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "quartiere feltre" ~ "PARCO LAMBRO, FELTRE, UDINE",
    zone == "quartiere forlanini" ~ "FORLANINI, MECENATE, ORTOMERCATO, SANTA GIULIA",
    zone == "quartiere olmi" ~ "BAGGIO, Q. ROMANO, MUGGIANO",
    zone == "quarto cagnino" ~ "GALLARATESE, LAMPUGNANO, P. TRENNO, BONOLA",
    zone == "quarto oggiaro" ~ "QUARTO OGGIARO, SACCO",
    zone == "quinto romano" ~ "BAGGIO, Q. ROMANO, MUGGIANO",
    zone == "quintosole - chiaravalle" ~ "RONCHETTO, CHIARAVALLE, RIPAMONTI",
    zone == "repubblica" ~ "STAZIONE CENTRALE VIALE STELVIO",
    zone == "ripamonti" ~ "ORTLES, SPADOLINI, BAZZI",
    zone == "rogoredo" ~ "ORTLES, SPADOLINI, BAZZI",
    zone == "roserio" ~ "QUARTO OGGIARO, SACCO",
    zone == "rovereto" ~ "MAGGIOLINA, PARCO TROTTER, LEONCAVALLO",
    zone == "rubattino" ~ "LAMBRATE, RUBATTINO, ROMBON",
    zone == "san babila" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "san carlo" ~ "LORENTEGGIO, INGANNI, BISCEGLIE, SAN CARLO B.",
    zone == "san siro" ~ "IPPODROMO, CAPRILLI, MONTE STELLA",
    zone == "san vittore" ~ "PORTA TICINESE, PORTA GENOVA, VIA SAN VITTORE",
    zone == "sant'ambrogio" ~ "CENTRO STORICO -SANT`AMBROGIO, CADORNA, VIA DANTE",
    zone == "santa giulia" ~ "FORLANINI, MECENATE, ORTOMERCATO, SANTA GIULIA",
    zone == "scala - manzoni" ~ "CENTRO STORICO -DUOMO, SANBABILA, MONTENAPOLEONE, MISSORI, CAIROLI",
    zone == "sempione" ~ "PARCO SEMPIONE, ARCO DELLA PACE, CORSO MAGENTA",
    zone == "solari" ~ "SOLARI, P.TA GENOVA, ASCANIO SFORZA",
    zone == "ticinese" ~ "CENTRO STORICO -UNIVERSITA STATALE, SAN LORENZO",
    zone == "tre castelli - faenza" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "trenno" ~ "GALLARATESE, LAMPUGNANO, P. TRENNO, BONOLA",
    zone == "tripoli - soderini" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "turati" ~ "TURATI, MOSCOVA, CORSO VENEZIA",
    zone == "turro" ~ "LAMBRATE, RUBATTINO, ROMBON",
    zone == "udine" ~ "PARCO LAMBRO, FELTRE, UDINE",
    zone == "vercelli - wagner" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "via calizzano" ~ "GALLARATESE, LAMPUGNANO, P. TRENNO, BONOLA",
    zone == "via canelli" ~ "RONCHETTO, CHIARAVALLE, RIPAMONTI",
    zone == "via fra' cristoforo" ~ "BARONA, FAMAGOSTA, FAENZA",
    zone == "vialba" ~ "BOVISASCA, AFFORI, P. ROSSI , COMASINA",
    zone == "via marignano, 3" ~ "FORLANINI, MECENATE, ORTOMERCATO, SANTA GIULIA", 
    zone == "viale ungheria - mecenate" ~ "FORLANINI, MECENATE, ORTOMERCATO, SANTA GIULIA",
    zone == "vigentino - fatima" ~ "MAROCCHETTI, VIGENTINO, CHIESA ROSSA",
    zone == "villa san giovanni" ~ "MONZA, CRESCENZAGO, GORLA, QUARTIERE ADRIANO",
    zone == "vincenzo monti" ~ "CITY LIFE",
    zone == "washington" ~ "SEMPIONE, PAGANO, WASHINGTON",
    zone == "zara" ~ "SARCA, BICOCCA",
    #TRUE ~ NA_character_
  ))

table(data$zone_omi, useNA = "ifany")
length(table(data$zone_omi, useNA = "ifany"))

# to visualize the average selling price across zones
train$zone_omi <- data$zone_omi[1:8000]
test$zone_omi <- data$zone_omi[8001:nrow(data)]

avg_price<- train %>%
  group_by(zone_omi) %>%
  summarise(avg_price = mean(selling_price, na.rm = TRUE))

data.sp=sp::merge(loc.poly, avg_price, by.y = "zone_omi", by.x ="Zona_Descr",all.x=T) 

map0 <- ggplot(data = data.sp) +
  geom_sf(aes(fill = avg_price, geometry = geometry), color = "white", size = 0.2) +
  scale_fill_viridis(name = "Avg. Price (€)", na.value = "gray", option = "plasma",
                     direction = -1) +
  labs(
    title = "Average Selling Price by Zone",
  ) +
  annotation_north_arrow(which_north = "true", location = "tl", style = north_arrow_fancy_orienteering) +
  annotation_scale(location = "br", width_hint = 0.4) +
  theme_light() +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12),
    legend.position = "right"
  )

map0

# grouping smaller zones for variable usage
data <- data %>%
  mutate(zone = case_when(
    zone == "corso magenta" ~ "sant'ambrogio",
    zone == "largo caioroli 2" ~ "duomo", 
    zone == "via marignano, 3" ~ "porta venezia",
    zone == "via fra' cristoforo" ~ "ticinese",
    zone == "cascina gobba" ~ "cimiano",
    zone == "parco lambro" ~ "lambrate", 
    zone == "quadrilatero della moda" ~ "brera",
    zone == "via calizzano" ~ "san siro",
    zone == "via canelli" ~ "niguarda",
    zone == "scala - manzoni" ~ "duomo",
    zone == "qt8" ~ "gallaratese",
    zone == "molise - cuoco" ~ "cuoco",
    zone == "bologna - sulmona" ~ "sulmona",
    zone == "san vittore" ~ "san vittore carcere",
    zone == "ponte nuovo" ~ "via padova, zona ponte nuovo",
    zone == "vercelli - wagner" ~ "piazza wagner",
    zone == "cermenate - abbiategrasso" ~ "piazza abbiategrasso",
    TRUE ~ zone
  ))

### distance from duomo ###
duomo_coords <- data.frame(
  name = "Duomo di Milano",
  lon = 9.191383,
  lat = 45.464211
)

zone_tab <- table(data$zone)
names_vec <- names(zone_tab)
names_vec <- paste(names_vec, "Milano, Italia")
coords <- geo(names_vec, method = "arcgis")
coords <- as.data.frame(coords)
colnames(coords)[1] = 'zone'
coords$zone <- names_vec
summary(coords)
str(coords)

coords_clean <- coords %>%
  mutate(zone_clean = str_remove(zone, " Milano, Italia"))
coords_clean <- subset(coords_clean, select = -c(zone))
data <- data %>%
  left_join(coords_clean, by = c("zone" = "zone_clean"))

data$dist_duomo <- sapply(1:nrow(data), function(i) { # in meters
  distHaversine(
    c(data$long[i], data$lat[i]),
    c(duomo_coords$lon, duomo_coords$lat)
  )
})

print(unique(data[, c("zone", "dist_duomo")]))
cor(data$dist_duomo, data$selling_price, use = "complete")
# negative correlation: the farther you are from duomo, the more the selling 
# price tends to decrease


### distance from the closest metro stop ###
MM<-st_read("tpl_metrofermate.shp",quiet=TRUE); st_crs(MM) 
data.sp_metro <- st_as_sf(data, coords = c("long", "lat"), crs = 4326, remove = FALSE)
data.sp_metro <- st_transform(data.sp_metro, crs = 32632)
MM <- st_transform(MM, crs = 32632)
distance <- st_distance(data.sp_metro, MM)
idx_min <- apply(distance, 1, which.min)
dist_min <- apply(distance, 1, min)
data.sp_metro <- data.sp_metro %>%
  mutate(
    distance_metro = as.numeric(dist_min),
  )
data <- st_drop_geometry(data.sp_metro)

print(unique(data[, c("zone", "distance_metro")]))


## car parking -----------------------------------------------------------------
table(data$car_parking, useNA = "ifany")

str(data$car_parking)

fun_parking <- function(df) {
  car_parking <- df$car_parking
  n <- nrow(df)
  car_parking_box <- numeric(n)
  car_parking_shared <- numeric(n)
  
  extract_first_number <- function(text) {
    match <- regmatches(text, regexpr("\\d+", text))
    if (length(match) > 0) return(as.numeric(match)) else return(0)
  }
  
  for (i in seq_len(n)) {
    text <- car_parking[i]
    
    if (is.na(text) || text == "" || text == "no") {
      next
    }
    
    if (grepl("box", text)) {
      car_parking_box[i] <- extract_first_number(text)
    }
    
    if (grepl("shared", text)) {
      all_numbers <- gregexpr("\\d+", text)
      nums <- regmatches(text, all_numbers)[[1]]
      car_parking_shared[i] <- if (length(nums) > 1) 
        as.numeric(nums[2]) 
      else as.numeric(nums[1])
    }
  }
  df <- df %>%
    mutate(car_parking_box = car_parking_box, car_parking_shared = car_parking_shared)
  return(df)
}

data <- fun_parking(data)

data <- subset(data, select = -c(car_parking))
table(data$car_parking_box, data$car_parking_shared)

## other features --------------------------------------------------------------
# separation "|"
features_list <- strsplit(as.character(data$other_features), " \\| ")
feature_freq <- table(unlist(features_list), useNA = "always")
feature_freq

data$partially_furnished <- as.numeric(grepl("only kitchen furnished|partially furnished", 
                                             data$other_features, ignore.case = TRUE))
data$fully_furnished <- as.numeric(grepl("furnished", data$other_features, ignore.case = TRUE) & 
                                     !data$partially_furnished)
table(data$fully_furnished, data$partially_furnished)

# everything considered as 'features' and used to calculate a score
data$balconies <- as.numeric(grepl("balcony|balconies", data$other_features, ignore.case = TRUE))
data$garden <- as.numeric(grepl("private garden|shared garden|private and shared garden", 
                                data$other_features, ignore.case = TRUE))
data$cellar <- as.numeric(grepl("cellar", data$other_features, ignore.case = TRUE))
data$alarm <- as.numeric(grepl("alarm system", data$other_features, ignore.case = TRUE))
data$tv <- as.numeric(grepl("tv system", data$other_features, ignore.case = TRUE))
data$closet <- as.numeric(grepl("closet", data$other_features, ignore.case = TRUE))
data$electric_gate <- as.numeric(grepl("electric gate", data$other_features, ignore.case = TRUE))
data$concierge_disabled_access <- as.numeric(grepl("concierge|disabled access", data$other_features, ignore.case = TRUE))
data$optic_fiber <- as.numeric(grepl("optic fiber", data$other_features, ignore.case = TRUE))
data$security_reception <- as.numeric(grepl("security door|reception", data$other_features, ignore.case = TRUE))
data$terrace <- as.numeric(grepl("terrace", data$other_features, ignore.case = TRUE))
data$video_entryphone <- as.numeric(grepl("video entryphone", data$other_features, ignore.case = TRUE))
data$tavern <- as.numeric(grepl("tavern", data$other_features, ignore.case = TRUE))
data$pool <- as.numeric(grepl("pool", data$other_features, ignore.case = TRUE))
data$tennis <- as.numeric(grepl("tennis court", data$other_features, ignore.case = TRUE))
data$fireplace <- as.numeric(grepl("fireplace", data$other_features, ignore.case = TRUE))
data$hydromassage <- as.numeric(grepl("hydromassage", data$other_features, ignore.case = TRUE))

mod_weights <- lm(selling_price ~ balconies + garden + cellar + alarm + tv + closet +
                    electric_gate + concierge_disabled_access + optic_fiber +
                    security_reception + terrace + video_entryphone + fireplace +
                    tavern + tennis + pool + hydromassage, data = data)

summary(mod_weights)

data$features_score <- with(data,
                            75265 * balconies +
                              (-90817) * garden +
                              59580 * cellar +
                              219560 * alarm +
                              (-69577) * tv +
                              83436 * closet +
                              (-72231) * electric_gate +
                              160841 * concierge_disabled_access +
                              (-33827) * optic_fiber +
                              44257 * security_reception +
                              183318 * terrace +
                              32505 * video_entryphone +
                              344243 * fireplace +
                              120280 * tavern +
                              (-217872) * tennis +
                              191683 * pool +
                              178178 * hydromassage
)
# normalized
data$features_score <- (data$features_score - min(data$features_score, na.rm = TRUE)) /
  (max(data$features_score, na.rm = TRUE) - min(data$features_score, na.rm = TRUE))

hist(data$features_score, col = "#80cdc1", main="Histogram of features_score",
     xlab = "score")


data$exposure <- as.numeric(grepl("exposure", data$other_features, ignore.case = TRUE))

fun_exposure_score <- function(data) {
  data$exposure_score <- 1 # base score
  internal <- grepl("internal exposure", data$other_features, ignore.case = TRUE)
  external <- grepl("external exposure", data$other_features, ignore.case = TRUE)
  south <- grepl("exposure.*south", data$other_features, ignore.case = TRUE)
  east <- grepl("exposure.*east", data$other_features, ignore.case = TRUE)
  west <- grepl("exposure.*west", data$other_features, ignore.case = TRUE)
  north <- grepl("exposure.*north", data$other_features, ignore.case = TRUE)
  double <- grepl("double exposure", data$other_features, ignore.case = TRUE)
  exposure_category <- rep("none", nrow(data))
  # order: double > cardinal directions > external > internal
  exposure_category[internal] <- "internal"
  exposure_category[external] <- "external"
  exposure_category[north] <- "north"
  exposure_category[west] <- "west"
  exposure_category[east] <- "east"
  exposure_category[south] <- "south"
  exposure_category[double] <- "double"
  # qualitative scores based on category
  scores <- c(
    "none" = 1.0,
    "internal" = 1.2,
    "external" = 1.8,
    "north" = 2.0,
    "west" = 2.5,
    "east" = 3.0,
    "south" = 4.0,
    "double" = 4.5
  )
  data$exposure_score <- scores[exposure_category]
  return(data$exposure_score)
}

data$exposure_score <- 1
internal <- grepl("internal exposure", data$other_features, ignore.case = TRUE)
external <- grepl("external exposure", data$other_features, ignore.case = TRUE)
south <- grepl("exposure.*south", data$other_features, ignore.case = TRUE)
east <- grepl("exposure.*east", data$other_features, ignore.case = TRUE)
west <- grepl("exposure.*west", data$other_features, ignore.case = TRUE)
north <- grepl("exposure.*north", data$other_features, ignore.case = TRUE)
double <- grepl("double exposure", data$other_features, ignore.case = TRUE)

# according to priority order
data$exposure_score[internal] <- 0.9 # lowest
data$exposure_score[external] <- 1.1   
data$exposure_score[north] <- 1.0      
data$exposure_score[west] <- 1.3       
data$exposure_score[east] <- 1.4       
data$exposure_score[south] <- 1.6      
data$exposure_score[double] <- 1.8 # highest

table(data$exposure_score)

data$exposure_score <- fun_exposure_score(data)
table(data$exposure_score)

# windows
data$double_glass <- as.numeric(grepl("double glass", data$other_features, ignore.case = TRUE))
data$triple_glass <- as.numeric(grepl("triple glass", data$other_features, ignore.case = TRUE))
data$window_pvc   <- as.numeric(grepl("pvc", data$other_features, ignore.case = TRUE))
data$window_metal <- as.numeric(grepl("metal", data$other_features, ignore.case = TRUE))
data$window_wood  <- as.numeric(grepl("wood", data$other_features, ignore.case = TRUE))
sum(!data$window_metal & !data$window_pvc & !data$window_wood)
sum(!data$double_glass & !data$triple_glass)



data <- subset(data, select = -c(other_features))

## rooms number ----------------------------------------------------------------

if (is.factor(data$rooms_number)) {
  data$rooms_number <- as.character(data$rooms_number)
}
data$rooms_number[data$rooms_number == "5+"] <- "6"
data$rooms_number <- as.numeric(data$rooms_number)

## bathrooms number ------------------------------------------------------------
if (is.factor(data$bathrooms_number)) {
  data$bathrooms_number <- as.character(data$bathrooms_number)
}
data$bathrooms_number[data$bathrooms_number == "3+"] <- "4"
data$bathrooms_number <- as.numeric(data$bathrooms_number)

data$bathrooms_number[data$bathrooms_number > data$rooms_number & 
                        !is.na(data$bathrooms_number) & 
                        !is.na(data$rooms_number)] <- NA

mod_bath <- mod_contingenza_singola(data, "bathrooms_number", "rooms_number")

na_indices <- is.na(data$bathrooms_number)
if(sum(na_indices) > 0) {
  data$bathrooms_number[na_indices] <- mod_bath$predici(data[na_indices, ])
}

data$bathrooms_number <- as.numeric(data$bathrooms_number)


## square meters ---------------------------------------------------------------
dataa <- data
boxplot(data$square_meters)
summary(data$square_meters)
table(data$square_meters, useNA = "always")
area_small <- data[!is.na(data$square_meters) & data$square_meters <= 12, ] # unrealistic square meters
data$square_meters[!is.na(data$square_meters) & data$square_meters <= 12] <- NA

tot_rooms <- data$bathrooms_number + data$rooms_number
sqmt_per_room <- data$square_meters/tot_rooms
boxplot(sqmt_per_room)
summary(sqmt_per_room)

# conservative approach
area_big <- data[data$square_meters >= 600 & !is.na(data$square_meters), ]
# 800 square meters for 1 bathroom + 1 room & 800 square meters in duomo
data$square_meters[!is.na(data$square_meters) & data$square_meters == 800] <- NA
summary(data$square_meters)

data_lm <- data
mod1 <- lm(log(square_meters) ~ rooms_number + bathrooms_number, data = data_lm)
summary(mod1)

missing_indices <- is.na(data$square_meters)
pred1 <- exp(predict(mod1, newdata = data_lm[missing_indices, ]))
summary(pred1)
summary(data_lm$square_meters)
data_lm$square_meters[missing_indices] <- pred1
data$square_meters <- data_lm$square_meters
summary(data$square_meters)

## floor -----------------------------------------------------------------------
data$floor <- dplyr::case_when(
  data$floor == "semi-basement" ~ 0,
  data$floor == "ground floor"  ~ 0,
  data$floor == "mezzanine"     ~ 1,
  TRUE ~ as.numeric(data$floor)
)


## total floors ----------------------------------------------------------------
if (is.factor(data$total_floors_in_building)) {
  data$total_floors_in_building <- as.character(data$total_floors_in_building)
}
data$total_floors_in_building[data$total_floors_in_building == "1 floor"] <- "1"
data$total_floors_in_building <- as.numeric(data$total_floors_in_building)

table(data$total_floors_in_building, useNA = "always")
boxplot(data$total_floors_in_building)

data_lm <- data
mod_floor <- lm(total_floors_in_building ~ floor + cellar +
                  concierge_disabled_access + square_meters +
                  floor*concierge_disabled_access + zone +
                  rooms_number, data = data_lm)
summary(mod_floor)

na_indices <- is.na(data_lm$total_floors_in_building)
predicted_floors <- predict(mod_floor, newdata = data_lm[na_indices, ])
data_lm$total_floors_in_building[na_indices] <- round(predicted_floors)

table(data_lm$total_floors_in_building, useNA = "always")
table(data$total_floors_in_building, useNA = "always")
data$total_floors_in_building <- data_lm$total_floors_in_building

invalid_indices <- which(data$total_floors_in_building < data$floor)

data$total_floors_in_building[invalid_indices] <- pmax(
  data$total_floors_in_building[invalid_indices],
  data$floor[invalid_indices]
)

## lift ------------------------------------------------------------------------
table(data$lift, useNA = "ifany")
table(data$lift, data$total_floors_in_building)
# input based on the total number of floors
mod_lift <- mod_contingenza_singola(data, "lift", "total_floors_in_building")


na_indices <- is.na(data$lift)
if(sum(na_indices) > 0) {
  data$lift[na_indices] <- mod_lift$predici(data[na_indices, ])
}
data$lift <- ifelse(data$lift == "yes", 1, 0)


## heating_centralized ---------------------------------------------------------
table(data$heating_centralized, useNA = "always")
table(data$heating_centralized, data$total_floors_in_building)
# tall buildings often have centralized heating systems, while in low-rise buildings
# is more common to have independent heating systems

mod_heating <- mod_contingenza_singola(data, "heating_centralized", "total_floors_in_building")
na_indices <- is.na(data$heating_centralized)
if(sum(na_indices) > 0) {
  data$heating_centralized[na_indices] <- mod_heating$predici(data[na_indices, ])
}

data$heating_centralized <- ifelse(data$heating_centralized == "central", 1, 0)


## year of construction ---------------------------------------------------------
# remove cadastral error
data$year_of_construction[data$year_of_construction == 1111] <- NA
old_year <- data[data$year_of_construction < 1600 & !is.na(data$year_of_construction), ] # casi sospetti
data$year_of_construction[data$year_of_construction < 1600 & !is.na(data$year_of_construction)] <- NA

table(data$year_of_construction, useNA = "always")
current_year <- 2028
data$age <- current_year - data$year_of_construction
table(data$age, useNA = "always")
hist(data$age, breaks = 100)
boxplot(data$age)
hist(log(data$age))

#mod_year <- mod_contingenza_singola(data, "year_of_construction", "zone")
data_lm <- data
mod2 <- lm(log(age) ~ terrace + garden + electric_gate +
             cellar + closet + alarm + car_parking_box + car_parking_shared +
             total_floors_in_building + zone + video_entryphone,
           data = data_lm)
summary(mod2)

missing_age_idx <- which(is.na(data_lm$age))
pred_data <- data[missing_age_idx, ]
pred_age <- exp(predict(mod2, newdata = pred_data))
data_lm$age[missing_age_idx] <- round(pred_age)
data_lm$year_of_construction[missing_age_idx] <- current_year - round(pred_age)

boxplot(data$age)
boxplot(data_lm$age)
data$age <- data_lm$age
data$year_of_construction <- data_lm$year_of_construction

#table(data$year_of_construction, useNA = "always")
#table(data$age, useNA = "always")

## conditions -------------------------------------------------------------------
data$conditions <- factor(data$conditions, levels = c(
  "excellent / refurbished",
  "good condition / liveable", 
  "new / under construction", 
  "to be refurbished"
))

data <- data %>% 
  mutate(
    construction_period = cut(
      year_of_construction, 
      breaks = c(1000, 1849, 1918, 1945, 1970, 1990, 2010, 2030),
      labels = c("Pre-1850", "1850-1918", "1919-1945", "1946-1970", "1971-1990", "1991-2010", "Post 2010" )
    )
  )

mod_cond <- mod_contingenza_singola(data, "conditions", "construction_period")
na_indices <- is.na(data$conditions)
if(sum(na_indices) > 0) {
  data$conditions[na_indices] <- mod_cond$predici(data[na_indices, ])
}

## energy efficiency class -----------------------------------------------------
data$energy_efficiency_class <- as.character(data$energy_efficiency_class)
data$energy_efficiency_class[data$energy_efficiency_class == ","] <- NA
table(data$energy_efficiency_class, useNA = "always")


mod_energy <- mod_contingenza_singola(data, "energy_efficiency_class", "construction_period")
# low accuracy but 3 times better than random guessing
na_indices <- is.na(data$energy_efficiency_class)
if(sum(na_indices) > 0) {
  data$energy_efficiency_class[na_indices] <- mod_energy$predici(data[na_indices, ])
}

energy_order <- c("g", "f", "e", "d", "c", "b", "a")
data$energy_efficiency_class <- as.numeric(match(data$energy_efficiency_class, energy_order))

## condominium fees ------------------------------------------------------------
if (is.factor(data$condominium_fees)) {
  data$condominium_fees <- as.character(data$condominium_fees)
}

data$condominium_fees[data$condominium_fees == "No condominium fees"] <- "0"
data$condominium_fees <- as.numeric(data$condominium_fees)
table(is.na(data$condominium_fees))

# to identify extreme values
boxplot(data$condominium_fees)
summary(data$condominium_fees)
highfee <- data[data$condominium_fees >= 1500 & !is.na(data$condominium_fees), ]

data$condominium_fees[data$condominium_fees > 1500  & !is.na(data$condominium_fees)] <- NA

data_lm <- data
missing_indices <- is.na(data$condominium_fees)


mod3 <- lm(log(condominium_fees + 1) ~ exposure_score +
             concierge_disabled_access + tv + security_reception + alarm +
             conditions + energy_efficiency_class  + features_score +
             heating_centralized + closet + garden,
           data = data_lm)
summary(mod3)

pred3 <- exp(predict(mod3, newdata = data_lm[missing_indices, ])) - 1
summary(pred3)
data_lm$condominium_fees[missing_indices] <- round(pred3)
table(data_lm$condominium_fees, useNA = "always")
data$condominium_fees <- data_lm$condominium_fees


# some simplifications ---------------------------------------------------------
data <- subset(data, select = -c(year_of_construction, construction_period))
#str(data)

colnames(data)[caret::nearZeroVar(data)]
table(data$tavern)
table(data$pool)
table(data$tennis)
table(data$fireplace)
table(data$hydromassage)
data <- subset(data, select = -c(tavern, pool, tennis, fireplace, hydromassage))

data <- subset(data, select = -c(zone_omi))
data$zone <- as.factor(data$zone)
data$conditions <- as.factor(data$conditions)
vis_dat(data)
skimr::skim(data)

cor(data$square_meters, data$selling_price, use = "complete")
dataa <- data

write.csv(data.frame(data), "data_clean.csv", row.names = FALSE)

# train, test, validation ------------------------------------------------------

train_validation <- data[1:8000,]
test1 <- data[8001:nrow(data), ]
set.seed(111)
campione <- sample(nrow(train_validation), size = nrow(train_validation)*0.5, replace = F)
train1 <- train_validation[campione, ]
validation1 <- train_validation[-campione,]
skimr::skim(train1)

plot(train1$square_meters, train1$selling_price,
     xlab = "Square meters", ylab = "Selling price", pch = 16, cex = 0.8)
cor(train1$square_meters, train1$selling_price)

train1$lpsm <- log(train1$selling_price/train1$square_meters)
actual_price_train <- train1$selling_price
train1$selling_price <- NULL
validation1$lpsm <- log(validation1$selling_price/validation1$square_meters)
actual_price <- validation1$selling_price
validation1$selling_price <- NULL
cor(train1$dist_duomo, train1$lpsm)
cor(train1$bathrooms_number, train1$lpsm)

numerical_data <-train1[, sapply(train1, is.numeric)]
cor_matrix <- cor(numerical_data, use = "complete.obs")
corrplot(cor_matrix, method = "circle", type = "upper", tl.cex = 0.8)


# median -----------------------------------------------------------------------

y_hat_median <- rep(median(train1$lpsm), nrow(validation1))
predicted_price <- exp(y_hat_median) * validation1$square_meters
MAE(actual_price, predicted_price) # 178575.9

y_hat_median <- rep(median(train1$lpsm), nrow(train1))
predicted_price <- exp(y_hat_median) * train1$square_meters
MAE(actual_price_train, predicted_price) # 168635.3


# simple linear regression model -----------------------------------------------
m_simple <- lm(lpsm ~ bathrooms_number +
                 lift + floor + total_floors_in_building + 
                 condominium_fees + age, 
               data = train1)

summary(m_simple)

y_hat_simple <- predict(m_simple, newdata = train1)
predicted_price <- exp(y_hat_simple) * train1$square_meters
MAE(actual_price_train, predicted_price) # 154849.9

y_hat_simple <- predict(m_simple, newdata = validation1)
predicted_price <- exp(y_hat_simple) * validation1$square_meters
MAE(actual_price, predicted_price) # 163983.3



# full linear regression model -------------------------------------------------
dim(model.matrix(lpsm ~ ., data = train1)[, -1]) # 4000 x 179
m_full <- lm(lpsm ~ ., data = train1)
summary(m_full)

y_hat_full <- predict(m_full, newdata = validation1)
predicted_price <- exp(y_hat_full) * validation1$square_meters
MAE(actual_price, predicted_price) # 84226.19

y_hat_full <- predict(m_full, newdata = train1)
predicted_price <- exp(y_hat_full) * train1$square_meters
MAE(actual_price_train, predicted_price) # 79899.99


# forward and backward regression ----------------------------------------------

## forward
p_max <- 175

m_forward <- regsubsets(lpsm ~ ., 
                        data = train1[, -c(13:16)], 
                        method = "forward", 
                        nvmax = p_max, 
                        really.big = TRUE)
n <- numeric(p_max)
val <- numeric(p_max)

for (i in 1:p_max) {
  y_hat_train <- tryCatch(
    predict(m_forward, data = train1[, -c(13:16)], newdata = train1[, -c(13:16)], id = i),
    error = function(e) rep(NA, nrow(train1[, -c(13:16)]))
  )
  y_hat_val <- tryCatch(
    predict(m_forward, data = train1[, -c(13:16)], newdata = validation1[, -c(13:16)], id = i),
    error = function(e) rep(NA, nrow(validation1[, -c(13:16)]))
  )
  
  n[i] <- MAE(exp(y_hat_train) * train1$square_meters, actual_price_train)
  val[i] <- MAE(exp(y_hat_val) * validation1$square_meters, actual_price)
}

par(mfrow = c(1,2))
plot(1:p_max, n, sub= "Training",main="Stepwise - forward regression", xlab="Number of covariates included in the model", ylab="MAE")
abline(v=which.min(n),lty=2, col="red")
plot(1:p_max, val, sub= "Validation",main="Stepwise - forward regression", xlab="Number of covariates included in the model", ylab="MAE")
abline(v=which.min(val),lty=2, col="red")
par(mfrow = c(1,1))

# secondo la forward regression il modello migliore nel training
# è quello con 168 variabili
which.min(n) # 168
min(n) # 79884.98
val[168] # 84211.8
# coef(m_forward, 168, train1[, -c(13:16)]) #con questi coefficienti

#mentre il validation predilige quello con 146 covariate
which.min(val) # 146
n[146] # 80205.26
min(val) # 84184.68
# coef(m_forward, 146 , train1[-c(13:16)]) #con questi coefficienti

fit_forward_summary <- m_forward %>%
  tidy() %>%
  rowwise() %>%
  ungroup()


## backward
p_max<-175
m_backward <- regsubsets(lpsm ~ .,
                         data = train1[, -c(13:16)], method = "backward", nbest = 1, nvmax = p_max, really.big = TRUE)
sum_backward <- summary(m_backward)
which(sum_backward$which[1, ])
which(sum_backward$which[2, ])
which(sum_backward$which[3, ])
which(sum_backward$which[4, ])

n<-numeric(0)
val<-numeric(0)

for (i in 1:p_max) {
  y_hat_train <- tryCatch(
    predict(m_backward, data = train1[, -c(13:16)], newdata = train1[, -c(13:16)], id = i),
    error = function(e) rep(NA, nrow(train1[, -c(13:16)]))
  )
  y_hat_val <- tryCatch(
    predict(m_backward, data = train1[, -c(13:16)], newdata = validation1[, -c(13:16)], id = i),
    error = function(e) rep(NA, nrow(validation1[, -c(13:16)]))
  )
  
  n[i] <- MAE(exp(y_hat_train) * train1$square_meters, actual_price_train)
  val[i] <- MAE(exp(y_hat_val) * validation1$square_meters, actual_price)
}

par(mfrow = c(1,2))
plot(1:p_max, n, sub= "Training",main="Stepwise - backward regression", xlab="Number of covariates included in the model", ylab="MAE")
abline(v=which.min(n),lty=2, col="red")
plot(1:p_max, val, sub= "Validation",main="Stepwise - backward regression", xlab="Number of covariates included in the model", ylab="MAE")
abline(v=which.min(val),lty=2, col="red")
par(mfrow = c(1,1))

# secondo la backward regression il modello migliore nel training
# è quello con 165 variabili
which.min(n) # 165
n[165] # 79884.71
val[165] # 84203.79
#mentre il validation predilige quello con 161 covariate
which.min(val) # 161
min(val) # 84182.55
n[161] # 79924.3
# which(sum_backward$which[161, ]) 
coef(m_backward, 161, train1) #con questi coefficienti
fit_backward_summary <- m_backward %>%
  tidy() %>%
  rowwise() %>%
  ungroup()

# principal component regression -----------------------------------------------

m_pcr <- pcr(lpsm ~ ., data = train1, center = TRUE, scale = TRUE, validation = "CV")
summary(m_pcr)
m_pcr$ncomp
msep_obj <- MSEP(m_pcr)
plot(msep_obj, legendpos = "topright")
ncomp_opt <- which.min(msep_obj$val[1,1,])
print(paste("Numero ottimale di componenti:", ncomp_opt))

MAE(exp(predict(m_pcr, ncomp = 177))*train1$square_meters, actual_price_train) # 79894.59
MAE(exp(predict(m_pcr, newdata = validation1, ncomp = 177))*validation1$square_meters, actual_price) # 86039.04
# no ha benefici a meno che p = k (quindi = OLS)

# ridge regression -------------------------------------------------------------
X_shrinkage <- model.matrix(lpsm ~ ., data = train1)[, -1]
y_shrinkage <- train1$lpsm
lambda_ridge_grid <- exp(seq(-6, 6, length = 100))
m_ridge <- glmnet(X_shrinkage, y_shrinkage, alpha = 0, lambda = lambda_ridge_grid)

resid_ridge <- matrix(0, nrow(validation1), length(lambda_ridge_grid))
resid_log_ridge <- matrix(0, nrow(validation1), length(lambda_ridge_grid))

y_hat_ridge <- predict(m_ridge, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_ridge_grid)
for (j in 1:length(lambda_ridge_grid)) {
  resid_ridge[, j] <- validation1$lpsm - y_hat_ridge[, j]
  resid_log_ridge[, j] <- log(validation1$lpsm) - log(y_hat_ridge[, j])
}

data_cv <- data.frame(
  lambda = lambda_ridge_grid,
  MAE = apply(resid_ridge, 2, function(x) mean(abs(x)))
)

lambda_ridge_optimal <- lambda_ridge_grid[which.min(data_cv$MAE)]
lambda_ridge_optimal # [1] 0.01061535

plot(data_cv$lambda, data_cv$MAE, type = "b", pch = 16, cex = 0.6, ylab = "MAE (validation)", xlab = expression(lambda))
abline(v = log(lambda_ridge_optimal), lty = "dashed")

y_hat_ridge <- predict(m_ridge, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_ridge_optimal)
y_hat_ridge_trans <- exp(y_hat_ridge) * validation1$square_meters
MAE(actual_price, y_hat_ridge_trans) # 84125.11

y_hat_ridge <- predict(m_ridge, newx = model.matrix(lpsm ~ ., data = train1)[, -1], s = lambda_ridge_optimal)
y_hat_ridge_trans <- exp(y_hat_ridge) * train1$square_meters
MAE(actual_price_train, y_hat_ridge_trans) # 79951.95

# lasso ------------------------------------------------------------------------
X_shrinkage <- model.matrix(lpsm ~ ., data = train1)[, -1]
y_shrinkage <- train1$lpsm
lambda_lasso_grid <- exp(seq(-6, 6, length = 100))

m_lasso <- glmnet(X_shrinkage, y_shrinkage, alpha = 1, lambda = lambda_ridge_grid)

resid_lasso <- matrix(0, nrow(validation1), length(lambda_lasso_grid))
resid_log_lasso <- matrix(0, nrow(validation1), length(lambda_lasso_grid))

y_hat_lasso <- predict(m_lasso, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_lasso_grid)
for (j in 1:length(lambda_lasso_grid)) {
  resid_lasso[, j] <- validation1$lpsm - y_hat_lasso[, j]
  resid_log_lasso[, j] <- log(validation1$lpsm) - log(y_hat_lasso[, j])
}

data_cv <- data.frame(
  lambda = lambda_lasso_grid,
  MAE = apply(resid_lasso, 2, function(x) mean(abs(x)))
)

lambda_lasso_optimal <- lambda_lasso_grid[which.min(data_cv$MAE)]
lambda_lasso_optimal # [1] 0.002478752

plot(data_cv$lambda, data_cv$MAE, type = "b", pch = 16, cex = 0.6, ylab = "MAE (validation)", xlab = expression(lambda))
abline(v = log(lambda_lasso_optimal), lty = "dashed")

y_hat_lasso <- predict(m_lasso, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_lasso_optimal)
y_hat_lasso_trans <- exp(y_hat_lasso) * validation1$square_meters
MAE(actual_price, y_hat_lasso_trans) # 84344.38

y_hat_lasso <- predict(m_lasso, newx = model.matrix(lpsm ~ ., data = train1)[, -1], s = lambda_lasso_optimal)
y_hat_lasso_trans <- exp(y_hat_lasso) * train1$square_meters
MAE(actual_price_train, y_hat_lasso_trans) # 81081.5

#elastic-net -----------------------------------------------------------------------------------------
# penalità 0.5
lambda_en_grid <- exp(seq(-10, 0, length = 100))
m_en <- glmnet(X_shrinkage, y_shrinkage, alpha = 0.5, lambda = lambda_en_grid)

resid_en <- matrix(0, nrow(validation1), length(lambda_en_grid))
resid_log_en <- matrix(0, nrow(validation1), length(lambda_en_grid))
y_hat_en <- predict(m_en, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_en_grid)

for (j in 1:length(lambda_en_grid)) {
  resid_en[, j] <- validation1$lpsm - y_hat_en[, j]
  resid_log_en[, j] <- log(validation1$lpsm) - log(y_hat_en[, j])
}

data_cv <- data.frame(
  lambda = lambda_en_grid,
  MAE = apply(resid_en, 2, function(x) mean(abs(x)))
)

lambda_en_optimal <- lambda_en_grid[which.min(data_cv$MAE)]
lambda_en_optimal #  0.002108842

y_hat_en <- predict(m_en, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], s = lambda_en_optimal)
y_hat_en_trans <- exp(y_hat_en)*validation1$square_meters
MAE(actual_price, y_hat_en_trans) #  83987.66

y_hat_en <- predict(m_en, newx = model.matrix(lpsm ~ ., data = train1)[, -1], s = lambda_en_optimal)
y_hat_en_trans <- exp(y_hat_en)*train1$square_meters
MAE(actual_price_train, y_hat_en_trans) # 80126.79

# LARS -------------------------------------------------------------------------

m_lar <- lars(X_shrinkage, y_shrinkage, type = "lar")
m_lar # the 1st variable included in the model is dist_duomo

plot(m_lar$df, m_lar$Cp, type = "b", xlab = "Degrees of freedom", ylab = "Cp of Mallow")
abline(v = which.min(m_lar$Cp)) # 166
# linea molto piatta da 150 degrees of freedom

y_hat_lar <- predict(m_lar, newx = model.matrix(lpsm ~ ., data = validation1)[, -1], 
                     s = which.min(m_lar$Cp))$fit
y_hat_lar_trans <- exp(y_hat_lar)*validation1$square_meters
MAE(actual_price, y_hat_lar_trans) # 83999.57

y_hat_lar <- predict(m_lar, newx = model.matrix(lpsm ~ ., data = train1)[, -1], 
                     s = which.min(m_lar$Cp))$fit
y_hat_lar_trans <- exp(y_hat_lar)*train1$square_meters
MAE(actual_price_train, y_hat_lar_trans) # 79980.74

# best choices: elastic net, lar, ridge


# GAM --------------------------------------------------------------------------

# simple GAM
m_gam_simple <- gam(lpsm ~ s(square_meters) + s(dist_duomo) + s(distance_metro) + s(age), 
                    data = train1)

summary(m_gam_simple)
plot(m_gam_simple, scale = 0, se = FALSE)

m_gam <- gam(lpsm ~ s(square_meters) + s(dist_duomo) + s(distance_metro) + s(age) + 
               bathrooms_number + rooms_number + s(total_floors_in_building) + 
               s(condominium_fees) + floor + s(lat) + s(long) + 
               features_score + exposure_score + zone + conditions + 
               heating_centralized + energy_efficiency_class + lift + 
               car_parking_box + garden + terrace, 
             data = train1, select = TRUE)

summary(m_gam)
plot(m_gam, scale = 0, se = FALSE)

y_hat_gam_simple <- predict(m_gam_simple, newdata = validation1)
y_hat_gam_simple_trans <- exp(y_hat_gam_simple) * validation1$square_meters
MAE_gam_simple <- mean(abs(actual_price - y_hat_gam_simple_trans)) # 110093.2

y_hat_gam_simple_train <- predict(m_gam_simple, newdata = train1)
y_hat_gam_simple_trans_train <- exp(y_hat_gam_simple_train) * train1$square_meters
MAE_gam_simple_train <- mean(abs(actual_price_train - y_hat_gam_simple_trans_train)) # 105792.7 

# GAM completo
y_hat_gam <- predict(m_gam, newdata = validation1)
y_hat_gam_trans <- exp(y_hat_gam) * validation1$square_meters
MAE_gam <- mean(abs(actual_price - y_hat_gam_trans)) # 83012.45

y_hat_gam_train <- predict(m_gam, newdata = train1)
y_hat_gam_trans_train <- exp(y_hat_gam_train) * train1$square_meters
MAE_gam_train <- mean(abs(actual_price_train - y_hat_gam_trans_train)) # 76106.91

k_list <- sapply(m_gam$smooth, function(x) x$bs.dim)
k_list


# submission EN ----------------------------------------------------------------
data1 <- train_validation
data1$lpsm <- log(data1$selling_price/data1$square_meters)
data1$selling_price <- NULL

X_shrinkage <- model.matrix(lpsm ~ ., data1)[,-1]
y_shrinkage <- data1$lpsm
lambda_en_grid <- exp(seq(-10, 0, length = 100))
m_en <- glmnet(X_shrinkage, y_shrinkage, alpha = 0.5, lambda = lambda_en_grid)

resid_en <- matrix(0, nrow(data1), length(lambda_en_grid))
resid_log_en <- matrix(0, nrow(data1), length(lambda_en_grid))
y_hat_en <- predict(m_en, newx = model.matrix(lpsm ~ ., data = data1)[, -1], s = lambda_en_grid)

for (j in 1:length(lambda_en_grid)) {
  resid_en[, j] <- data1$lpsm - y_hat_en[, j]
  resid_log_en[, j] <- log(data1$lpsm) - log(y_hat_en[, j])
}

data_cv <- data.frame(
  lambda = lambda_en_grid,
  MAE = apply(resid_en, 2, function(x) mean(abs(x)))
)

lambda_en_optimal <- lambda_en_grid[which.min(data_cv$MAE)]
lambda_en_optimal # 4.539993e-05
m_en <- glmnet(X_shrinkage, y_shrinkage, alpha = 0.5, lambda = lambda_en_optimal)

y_hat_en <- predict(m_en, newx = model.matrix( ~ ., data = test1)[, -1], 
                    s = lambda_en_optimal)
test1$prediction <- exp(y_hat_en)*test1$square_meters

print(paste("Lambda ottimale:", lambda_en_optimal))
print(paste("Numero di previsioni:", length(test1$prediction)))

prova <- data.frame(
  ID = test$ID,
  prediction = test1$prediction
)
write.csv(prova, "submission_Malvezzi.csv", row.names = FALSE)

#test1 <- subset(test1, select = -c(prediction))

# submission GAM ---------------------------------------------------------------

data1 <- train_validation
data1$lpsm <- log(data1$selling_price/data1$square_meters)
data1$selling_price <- NULL

m_gam_final <- gam(lpsm ~ s(square_meters) + s(dist_duomo) + s(distance_metro) + s(age) + 
                     bathrooms_number + rooms_number + s(total_floors_in_building) + 
                     s(condominium_fees) + floor + s(lat) + s(long) + 
                     features_score + exposure_score + zone + conditions + 
                     heating_centralized + energy_efficiency_class + lift + 
                     car_parking_box + garden + terrace, 
                   data = data1, select = TRUE)

summary(m_gam_final)

y_hat_gam_test <- predict(m_gam_final, newdata = test1)
test1$prediction <- exp(y_hat_gam_test) * test1$square_meters

prova_gam <- data.frame(
  ID = test$ID,
  prediction = test1$prediction
)

write.csv(prova_gam, "submission_Malvezzi.csv", row.names = FALSE)
