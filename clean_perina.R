# Federico Perina 932621 ----------------------------------------------------
data = read.csv("training.csv", header=T, row.names = "ID")
library(MASS)
library(tidyverse)
library(geosphere)
str(data)
skimr::skim(data)

# sistemazione pvc:
data$other_features = data$other_features %>%
  gsub("(pvc)([a-zA-Z])", "pvc | \\2", .) %>% # stacco pvc dalla parola successiva
  gsub("(property land)([0-9])", "property land | \\2", .) # property land era attaccata a 1 balcony

### other_features:-------------------------------------------------------------
# separo le feature
data2 = data %>%
  mutate(row_id = row_number()) %>%
  separate_rows(other_features, sep = " \\| ") %>%
  mutate(other_features = trimws(other_features))

# creo colonne dummies (1 se presente, 0 se assente)
data2 = data2 %>%
  mutate(value = 1) %>%
  pivot_wider(
    id_cols = row_id,
    names_from = other_features,
    values_from = value,
    values_fill = list(value = 0)
  )
data2 = data2[,-1]
skimr::skim(data2)

# unisco half-day concierge, full day concierge e reception:
data2["concierge/reception"] = ifelse(data2$`half-day concierge` == 1 | data2$`full day concierge` == 1 | data2$reception == 1, 1, 0)

# variabile categorica per l'exposure (internal, external e double):
data2 = data2 %>%
  mutate(exposure = case_when(
    `external exposure` == 1 ~ "external",
    `internal exposure` == 1 ~ "internal",
    `double exposure` == 1 ~ "double",
    TRUE ~ "other"
  ))

# variabile per i balconi e le terrazze:
data2["balcony/terrace"] = ifelse(data2$terrace == 1 | data2$balcony == 1 | data2$`6 balconies` == 1 | data2$`8 balconies` == 1 | 
                                  data2$`1 balcony` == 1, 1, 0)

# variabile per i tipi di giardino:
data2 = data2 %>%
  mutate(garden = case_when(
    `private garden` == 1 | `private and shared garden` == 1 ~ "private",
    `shared garden` == 1 ~ "shared",
    TRUE ~ "no garden"
  ))

# variabile per il tipo di infissi (legno, pvc e metallo):
data2["wood_frames"] = ifelse(data2$`window frames in glass / wood` == 1 |
                              data2$`window frames in double glass / wood` == 1 |
                              data2$`window frames in triple glass / wood` == 1, 1, 0)

# variabile per il tipo di vetro (singolo, doppio, triplo):
data2["single_glass"] = ifelse(data2$`window frames in glass / wood` == 1 |
                               data2$`window frames in glass / pvc` == 1 |
                               data2$`window frames in glass / metal` == 1, 1, 0)

data2 = data2 %>%
  mutate(furnished = case_when(
    furnished == 1 ~ "furnished",
    `partially furnished` == 1 ~ "partially furnished",
    TRUE ~ "not furnished"
  ))

# rimuovo tutte le variabili non piu' utili:
data2 = data2 %>%
  dplyr::select(-c(`half-day concierge`, `full day concierge`, reception, `internal exposure`, `external exposure`, `double exposure`,
            `exposure south`, `exposure south, east`, `exposure north, south, east, west`, `exposure north, south`,
            `exposure north, south, east`, `exposure north, south, east, west`, `exposure east, west`, `exposure north, west`,
            `exposure east`, `exposure north, east, west`, `exposure west`, `exposure north, south, west`, `partially furnished`,
            terrace, balcony, `property land`, `1 balcony`, `6 balconies`, `8 balconies`, `centralized tv system`, `single tv system`,
            `tv system with satellite dish`, `shared garden`, `private garden`, `private and shared garden`, `NA`,
            `window frames in glass / wood`, `window frames in glass / pvc`, `window frames in glass / metal`,
            `window frames in double glass / wood`, `window frames in double glass / pvc`, `window frames in double glass / metal`,
            `window frames in triple glass / wood`, `window frames in triple glass / pvc`, `window frames in triple glass / metal`,
            `exposure north`, `exposure north, east`, `exposure south, west`,`exposure south, east, west`, kitchen,
           `only kitchen furnished`, `disabled access`))

data2 = data2 %>%
  mutate(across(c(`optic fiber`, tavern, `security door`, cellar, 
                  `video entryphone`, `alarm system`, closet, `electric gate`, 
                  hydromassage, fireplace, attic, pool, `tennis court`,
                  `concierge/reception`, `balcony/terrace`, wood_frames,
                  single_glass, furnished, exposure, garden), as.factor))
skimr::skim(data2)

# aggiungo le variabili di other_features trasformate (e rimuovo other_features):
data = cbind(data, data2)
data = data %>%
  dplyr::select(-c(other_features))

skimr::skim(data)

### square_meters:--------------------------------------------------------------
table(data$square_meters, useNA = "always")
# un valore sotto ai 12 mq sembra essere incoerente con i valori dell'indivduo corrispondente, trasformo il valore in NA:
data = data %>%
  mutate(square_meters = case_when(
    square_meters <= 12 ~ NA,
    TRUE ~ square_meters
  ))
data[which(is.na(data$square_meters)),]$selling_price

### lift:-----------------------------------------------------------------------
table(data$lift, useNA = "always")
# trasformo yes = 1 e no = 0:
data$lift = as.numeric(as.factor(data$lift)) -1

### total_floors_in_building:---------------------------------------------------
table(as.numeric(data$total_floors_in_building), useNA = "always")
# trasformo la categoria "1 floor" in 1:
data$total_floors_in_building[data$total_floors_in_building == "1 floor"] = 1
# unisco tutte le case con 10 piani o piu:
data = data %>%
  mutate(total_floors_in_building = case_when(
    as.numeric(total_floors_in_building) >= 10 ~ "9+",
    TRUE ~ as.character(total_floors_in_building)
  ))
table(data$total_floors_in_building, useNA = "always")
table(data$total_floors_in_building, data$floor)

### car_parking:----------------------------------------------------------------
table(data$car_parking, useNA = "always")
levels(as.factor(data$car_parking))
data = data %>%
  mutate(car_parking = case_when(
    grepl("garage", car_parking, ignore.case = TRUE) ~ "garage/box",
    grepl("no", car_parking, ignore.case = TRUE) ~ "no",
    TRUE ~ "shared"
  ))
table(data$car_parking)

### availabilty:----------------------------------------------------------------
table(data$availability, useNA = "always")
data = data %>%
  mutate(
    # Estrai la data dalle stringhe tipo "available from 01/01/2023"
    extracted_date = str_extract(availability, "\\d{2}/\\d{2}/\\d{4}"),
    parsed_date = dmy(extracted_date),  # converte in oggetto Date
    
    # Nuova colonna con solo due categorie
    availability = case_when(
      availability == "available" ~ "available",
      !is.na(parsed_date) & parsed_date <= ymd("2024-12-31") ~ "available within two years",
      !is.na(parsed_date) & parsed_date > ymd("2024-12-31") ~ "available in more than two years",
      TRUE ~ NA_character_
    )
  )
# elimino le colonne extracted_date e parsed_date, non piu' utili:
data = data %>%
  dplyr::select(-c(extracted_date, parsed_date))

table(data$year_of_construction, data$conditions)
str(data)
# sposto gli individui con anno di costruzione 2023 e 2024 in "available within two years" e quelle dal 2025 in poi in
# "available in more than two years":
data = data %>%
  mutate(availability = case_when(
    year_of_construction %in% c(2023, 2024) & availability == "available" ~ "available within two years",
    year_of_construction >= 2025 & availability == "available" ~ "available in more than two years",
    TRUE ~ availability
  ))
table(data$availability, data$conditions, useNA="always")

### condominium_fees:-----------------------------------------------------------
# trasformo "no condominium fees" in 0:
data$condominium_fees[data$condominium_fees == "No condominium fees"] = 0
# trasformo i valori > 11000 in NA (probabili errori):
data$condominium_fees = as.numeric(data$condominium_fees)
data = data %>%
  mutate(condominium_fees = case_when(
    condominium_fees > 11000 ~ NA,
    TRUE ~ condominium_fees
  ))
table(as.numeric(data$condominium_fees), useNA = "always")

### zone:-----------------------------------------------------------------------
which(is.na(data$zone))
table(data$zone, useNA = "always")

dist_zone = data.frame(
  zone = c("quadronno - crocetta", "ticinese", "palestro", "brera", "porta venezia", 
           "arco della pace", "sempione", "turati", "borgogna - largo augusto", "missori", 
           "vincenzo monti", "lanza", "duomo", "carrobbio", "scala - manzoni", 
           "san babila", "cadorna - castello", "quadrilatero della moda",
           "porta romana - medaglie d'oro", "martini - insubria", "navigli - darsena", 
           "morgagni", "de angeli", "dezza", "pagano", "isola", "indipendenza", 
           "amendola - buonarroti", "corso genova", "piave - tricolore", "cadore", 
           "repubblica", "centrale", "buenos aires", "lodi - brenta", "corso san gottardo", 
           "montenero", "cenisio", "bocconi", "san carlo", "paolo sarpi", "vercelli - wagner", 
           "guastalla", "rubattino", "farini", "moscova", "washington", "ascanio sforza", 
           "solari", "melchiorre gioia", "zara", "arena", "city life", "frua", 
           "portello - parco vittoria", "garibaldi - corso como", "piazza napoli", 
           "porta nuova", "san vittore", "gallaratese", "giambellino", "cermenate - abbiategrasso",
           "vigentino - fatima", "rovereto", "pezzotti - meda", "dergano", "ghisolfa - mac mahon",
           "crescenzago", "villa san giovanni", "barona", "quartiere olmi", "famagosta",
           "tre castelli - faenza", "viale ungheria - mecenate", "cascina dei pomi", "san siro", "baggio", 
           "cantalupa - san paolo", "corvetto", "bruzzano", "bisceglie", "quinto romano", "qt8", 
           "città studi", "pasteur", "cascina merlata - musocco", "niguarda", "bovisa", 
           "cimiano", "quartiere adriano", "piazzale siena", "parco trotter", "molise - cuoco", 
           "roserio", "greco - segnano", "gambara", "ortica", "rogoredo", "bignami - ponale", 
           "certosa", "tripoli - soderini", "bologna - sulmona", "udine", "precotto", 
           "monte rosa - lotto", "turro", "chiesa rossa", "bande nere", "quartiere forlanini", 
           "ponte nuovo", "gorla", "bovisasca", "primaticcio", "via fra' cristoforo", 
           "affori", "argonne - corsica", "quarto oggiaro", "porta vittoria", "maggiolina", 
           "ripamonti", "casoretto", "istria", "ca' granda", "vialba", "prato centenaro", 
           "quintosole - chiaravalle", "santa giulia", "inganni", "comasina", "quarto cagnino", 
           "sant'ambrogio", "gratosoglio", "monte stella", "bicocca", "ponte lambro", 
           "trenno", "lambrate", "via canelli", "figino", "via calizzano", "lorenteggio", 
           "plebisciti - susa", "muggiano", "quartiere feltre", "cascina gobba", "parco lambro"),
  longitude = c(9.1918549, 9.1837887, 9.1996026, 9.1874068, 9.2051853, 9.1742533, 9.1682917, 9.1946796,
                9.1980432, 9.1884906, 9.1690085, 9.1815902, 9.1919429, 9.1813177, 9.1900182, 9.1969990,
                9.1767835, 9.1951715, 9.2101169, 9.2209893, 9.1696288, 9.2123140, 9.1481373, 9.1616095,
                9.1660462, 9.1898099, 9.2132199, 9.1517190, 9.1755234, 9.2061651, 9.2129602, 9.1988695,
                9.2060969, 9.2110256, 9.2183182, 9.1798076, 9.2052836, 9.1657118, 9.1871523, 9.1434214,
                9.1751551, 9.1552276, 9.2024805, 9.2554604, 9.1799501, 9.1849250, 9.1570942, 9.1764880,
                9.1623956, 9.1995499, 9.1946357, 9.1795271, 9.1576894, 9.1498421, 9.1464863, 9.1874564,
                9.1527380, 9.1953301, 9.1713335, 9.1121123, 9.1423274, 9.1762974, 9.2011449, 9.2194384,
                9.1788326, 9.1762181, 9.1600773, 9.2399984, 9.2266438, 9.1546830, 9.0816431, 9.1665103,
                9.1483846, 9.2508454, 9.2115598, 9.1304605, 9.0863314, 9.1579914, 9.2242604, 9.1741345,
                9.1139569, 9.0891011, 9.1364844, 9.2236325, 9.2182812, 9.1041991, 9.1918933, 9.1597554,
                9.2426101, 9.2457965, 9.1370530, 9.2253791, 9.2242630, 9.1242034, 9.2128533, 9.1421790,
                9.2467318, 9.2479677, 9.2071906, 9.1334870, 9.1399727, 9.2279333, 9.2366280, 9.2276605,
                9.1435048, 9.2227167, 9.1608482, 9.1361252, 9.2447626, 9.2370955, 9.2249727, 9.1561871,
                9.1303891, 9.1723419, 9.1723099, 9.2289088, 9.1375854, 9.2236994, 9.2013277, 9.2036471,
                9.2282325, 9.1980441, 9.2009948, 9.1291373, 9.1973050, 9.2085134, 9.2408535, 9.1239775,
                9.1633473, 9.1090585, 9.1638820, 9.1715555, 9.1344428, 9.2075123, 9.2639241, 9.1010977,
                9.2512533, 9.2528104, 9.0771489, 9.1610926, 9.1409823, 9.2200812, 9.0728595, 9.2448493,
                9.2641956, 9.2419599),
  latitude = c(45.4543369, 45.455595, 45.4730368, 45.4712356, 45.4721710, 45.4768829, 45.4751540, 45.4752910,
               45.4647364, 45.4607307, 45.4710942, 45.4713291, 45.4641892, 45.4602594, 45.4680566, 45.4660079,
               45.4681260, 45.4682332, 45.4544252, 45.4539556, 45.4477479, 45.4786499, 45.4690621, 45.4602568,
               45.4715433, 45.48766645, 45.4676288, 45.4711478, 45.4572295, 45.4678489, 45.4583853, 45.4805564,
               45.4839709, 45.4811965, 45.4427597, 45.4495428, 45.4567872, 45.4877441, 45.4499951, 45.4830863,
               45.4817502, 45.4684910, 45.4593325, 45.4782664, 45.4932121, 45.4776319, 45.4629993, 45.4447658,
               45.4552222, 45.4884801, 45.4959496, 45.4562075, 45.4783834, 45.4648742, 45.4887850, 45.4829767,
               45.4529223, 45.4777182, 45.4600816, 45.4302539, 45.4487613, 45.3990913, 45.4331793, 45.4955590,
               45.4418846, 45.5042041, 45.4948158, 45.5036758, 45.5203204, 45.4373609, 45.4536934, 45.4373777,
               45.4370742, 45.4509889, 45.4972552, 45.4789394, 45.4622552, 45.4184398, 45.4401682, 45.5265714,
               45.4553814, 45.4769300, 45.4848397, 45.4797591, 45.4911672, 45.5111849, 45.5179464, 45.5065037,
               45.4976348, 45.5163865, 45.4646212, 45.4929162, 45.4538568, 45.5190854, 45.5048036, 45.4649337,
               45.4699845, 45.4287264, 45.5231604, 45.4981439, 45.4559037, 45.4446635, 45.4910622, 45.5123635,
               45.4795257, 45.4992513, 45.4067542, 45.4611334, 45.4594607, 45.507878,45.5061964,  45.5188894,
               45.4568407, 45.4354349, 45.5157980, 45.4684086, 45.5107230, 45.4598303, 45.4962340, 45.4244082,
               45.4893009, 45.5018453, 45.5071510, 45.5163128, 45.5108157, 45.4045183, 45.4350595, 45.4549824,
               45.5286305, 45.4715679, 45.4321961, 45.4131957, 45.4908844, 45.5185100, 45.4431605, 45.4924291,
               45.4838657, 45.4902390, 45.4925633, 45.5296062, 45.4536158, 45.4678921, 45.4495831, 45.4913758,
               45.5101342, 45.4977392)
)

duomo = c(9.19429, 45.4641892)

# zone ha un NA, lo imputo a mano
which(is.na(data$zone))
data[2679,]
table(data$zone, useNA = 'always')
data <- mutate(data, zone = case_when(
  is.na(zone) ~ "città studi",
  TRUE ~ zone
))

dist_zone = dist_zone %>%
  rowwise() %>%
  mutate(distance_from_duomo_km = ifelse(!is.na(latitude) & !is.na(longitude),
                                         distHaversine(c(longitude, latitude), duomo) / 1000,
                                         NA_real_))
data = data %>%
  left_join(dist_zone, by = "zone") %>%
  mutate(distance = distance_from_duomo_km) %>%
  dplyr::select(-longitude, -latitude, -distance_from_duomo_km)

# Calcolo  del prezzo medio per metro quadro per zona
zone_price = data %>%
  group_by(zone) %>%
  summarise(
    # mean_price = mean(selling_price, na.rm = TRUE),
    mean_price_per_sqm = mean(selling_price / square_meters, na.rm = TRUE)
  ) %>%
  column_to_rownames("zone")  # usa le zone come nomi delle righe

# Calcolo della matrice di distanza euclidea usando la variabile:
dist_matrix = dist(zone_price, method = "euclidean")

# Clustering gerarchico con metodo ward.D2
hc = hclust(dist_matrix, method = "ward.D2")

# Dendrogramma
plot(hc, main = "Dendrogramma delle zone di Milano", xlab = "", sub = "", cex = 0.6)

# Tagliamo l'albero in k cluster
k <- 20
clusters = cutree(hc, k = k)

# Convertiamo in dataframe per il join
zone_clusters = data.frame(
  zone = names(clusters),
  zone_cluster_hc = as.factor(clusters)
)

# Aggiungiamo il cluster al dataset originale
data = data %>%
  left_join(zone_clusters, by = "zone")

data[which(data$zone_cluster_hc == 18),]$zone_cluster_hc = 20

### floor:----------------------------------------------------------------------
table(data$floor, useNA = "always")
# trasformo le variabili categoriali in numeriche, per rendere la variabile quantitativa:
data = data %>%
  mutate(floor = case_when(
    floor == "semi-basement" ~ "-1",
    floor == "ground floor" ~ "0",
    floor == "mezzanine" ~ "0.5",
    TRUE ~ floor
  ))
data$floor = as.numeric(data$floor)

### energy_efficiency_class:----------------------------------------------------
# trasformo le "," in NA:
data = data %>%
  mutate(energy_efficiency_class = case_when(
    energy_efficiency_class == "," ~ NA,
    TRUE ~ energy_efficiency_class
  ))
table(data$energy_efficiency_class, useNA = "always")

### imputazioni:----------------------------------------------------------------
# imputo gli NA di square_meters:
media = data %>%
  group_by(rooms_number, bathrooms_number) %>%
  summarize(media = as.integer(mean(square_meters, na.rm = TRUE)), .groups = "drop")
media1 = data %>%
  group_by(bathrooms_number) %>%
  summarize(media1 = as.integer(mean(square_meters, na.rm = TRUE)), .groups = "drop")
data = data %>%
  left_join(media, by = c("rooms_number", "bathrooms_number")) %>%
  left_join(media1, by = c("bathrooms_number")) %>%
  mutate(square_meters = case_when(
    !is.na(square_meters) ~ square_meters,
    !is.na(media) ~ media,
    TRUE ~ media1
  )) %>%
  dplyr::select(-media, -media1)
data[c(1174, 2501, 2571, 5854, 7776, 3037, 4637),]$square_meters
table(data$square_meters, useNA = "always")
table(data$rooms_number, data$bathrooms_number, useNA = "always")

# imputazione di bathrooms_number mediante regressione:
boxplot(data$square_meters ~ data$bathrooms_number)
data$bathrooms_number = factor(data$bathrooms_number, levels = c("1", "2", "3", "3+"), ordered = TRUE)
complete_data = data[!is.na(data$bathrooms_number), ]
missing_data  = data[is.na(data$bathrooms_number), ]
model_polr = polr(bathrooms_number ~ square_meters + rooms_number, data = complete_data)
summary(model_polr)
predicted_class = predict(model_polr, newdata = missing_data)
data$bathrooms_number[is.na(data$bathrooms_number)] = predicted_class
table(predicted_class, useNA = "always")

# dato che le variabili year_of_construction e availability sembrano essere altamente correlate, si potrebbero avere problemi dati
# da informazioni ridondanti (problemi di collinearita). imputo year_of_construction e rimuovo availability: 
table(data$year_of_construction, data$availability, useNA = "always")

media3 = data %>%
  group_by(conditions, energy_efficiency_class, availability) %>%
  summarize(media3 = as.integer(mean(year_of_construction, na.rm = TRUE)), .groups = "drop")
media2 = data %>%
  group_by(conditions, energy_efficiency_class) %>%
  summarize(media2 = as.integer(mean(year_of_construction, na.rm = TRUE)), .groups = "drop")
data = data %>%
  left_join(media3, by = c("conditions", "energy_efficiency_class", "availability")) %>%
  left_join(media2, by = c("conditions", "energy_efficiency_class")) %>%
  mutate(year_of_construction = case_when(
    !is.na(year_of_construction) ~ year_of_construction,
    !is.na(media3) ~ media3,
    TRUE ~ media2
  )) %>%
  dplyr::select(-media3, -media2)

table(data$year_of_construction, useNA = "always")

data = data %>%
  dplyr::select(-c(availability))

skimr::skim(data)

# imputazione per conditions -----------------------------------------------

table(data$conditions, useNA = 'always')
data$conditions = as.factor(data$conditions)

mod_cond = polr(conditions ~ year_of_construction + furnished, 
                 data[!is.na(data$conditions),])
pred_cond = predict(mod_cond, data[is.na(data$conditions),])
table(pred_cond, useNA = "always")

data$conditions[is.na(data$conditions)] = pred_cond

# imputazione per heating centralized -------------------------------------

table(data$heating_centralized, useNA = 'always')
class(data$heating_centralized)
data$heating_centralized = as.numeric(as.factor(data$heating_centralized)) - 1

mod_heat = glm(heating_centralized ~ bathrooms_number + rooms_number, 
                data = data[!is.na(data$heating_centralized),], 
                family = binomial(link = logit))
pred_heat = predict(mod_heat, data[is.na(data$heating_centralized),])
pred_heat = ifelse(pred_heat > 0.5, 1, 0)
table(pred_heat, useNA = 'always')
data$heating_centralized[is.na(data$heating_centralized)] = pred_heat

# lo ritrasformo nelle categorie iniziali
data$heating_centralized = ifelse(data$heating_centralized == 0, 'central', 
                                   'independent')
data$heating_centralized = as.factor(data$heating_centralized)

# imputazione per energy efficiency class ---------------------------------

data$energy_efficiency_class = factor(data$energy_efficiency_class,
                                       levels = sort(
                                         unique(data$energy_efficiency_class)))

mod_energy = polr(energy_efficiency_class ~ bathrooms_number + conditions +
                     heating_centralized,
                   data = data[!is.na(data$energy_efficiency_class),])
pred_energy = predict(mod_energy, data[is.na(data$energy_efficiency_class),])
data$energy_efficiency_class[is.na(data$energy_efficiency_class)] <- pred_energy

table(data$energy_efficiency_class, useNA = 'always')

# imputazione per total floors in building --------------------------------

table(data$total_floors_in_building, useNA = 'always')

data$total_floors_in_building = factor(data$total_floors_in_building, 
                                        levels = c("1", "2", "3", "4", "5", "6", "7",
                                                   "8", "9", "9+"), ordered = T)

mod_totfloor = polr(total_floors_in_building ~ floor + condominium_fees +
                       zone + year_of_construction,
                     data = data[!is.na(data$total_floors_in_building),])
pred_totfloor = predict(mod_totfloor, data[is.na(data$total_floors_in_building),])

table(pred_totfloor, useNA = 'always')
data$total_floors_in_building[is.na(data$total_floors_in_building)] <- pred_totfloor


# imputazione per lift ---------------------------------------------------

# essendo una variabile binary imputo i valori con un logit
data$lift = as.numeric(as.factor(data$lift)) - 1
mod_lift = glm(lift ~ total_floors_in_building, 
                family = binomial(link = logit), data[!is.na(data$lift),])

pred = predict(mod_lift, data[is.na(data$lift),])
# 1 per chi ha l'ascensore 0 altrimenti
pred = ifelse(pred > 0.5, 1, 0)
table(pred, useNA = 'always')
data$lift[is.na(data$lift)] <- pred
skimr::skim(data)

# condominium_fees:----------------------------------------------------
media3 = data %>%
  group_by(lift, total_floors_in_building, heating_centralized) %>%
  summarize(media3 = as.integer(mean(condominium_fees, na.rm = TRUE)), 
            .groups = "drop")

media4 = data %>%
  group_by(total_floors_in_building, heating_centralized) %>%
  summarize(media4 = as.integer(mean(condominium_fees, na.rm = TRUE)), 
            .groups = "drop")

data = data %>%
  left_join(media3, by = c("lift", "total_floors_in_building", 
                           "heating_centralized")) %>%
  left_join(media4, by = c("total_floors_in_building", 
                           "heating_centralized")) 

data = data %>%
  mutate(condominium_fees = case_when(
    !is.na(condominium_fees) ~ condominium_fees,
    !is.na(media3) ~ media3,
    TRUE ~ media4
  )) %>%
  dplyr::select(-c(media3, media4))

table(data$condominium_fees, useNA = "always")

### sistemazione variabili dummy di other_features:-----------------------------
ggplot(data, aes(x = fireplace, y = selling_price)) +
  geom_boxplot(color = "red")
ggplot(data, aes(x = `electric gate`, y = selling_price)) +
  geom_boxplot(color = "red")
data = data %>%
  dplyr::select(-c(`optic fiber`, `electric gate`))

# unisco in un'unica variabile ordinale quelle che possono indicare un livello di sicurezza:
data$`alarm system` = as.numeric(data$`alarm system`) - 1
data$`video entryphone` = as.numeric(data$`video entryphone`) - 1
data$`security door` = as.numeric(data$`security door`) - 1

data = data %>%
  mutate(security_level = rowSums(across(c(`alarm system`, `video entryphone`, `security door`))),
         security_level = factor(security_level, levels = 0:3, ordered = TRUE))
data = data %>%
  dplyr::select(-c(`alarm system`, `video entryphone`, `security door`))
table(data$security_level)

# elimino ulteriori variabili non significative:
data = data %>%
  dplyr::select(-c(attic, exposure, single_glass))

# unisco in un'unica variabile ordinale quelle che possono indicare un livello di lusso:
data$closet = as.numeric(data$closet) - 1
data$hydromassage = as.numeric(data$hydromassage) - 1
data$pool = as.numeric(data$pool) - 1
data$`tennis court` = as.numeric(data$`tennis court`) - 1

data = data %>%
  mutate(luxury_level = rowSums(across(c(closet, hydromassage, pool, `tennis court`))),
         luxury_level = factor(luxury_level, levels = 0:4, ordered = TRUE))
data = data %>%
  dplyr::select(-c(closet, hydromassage, pool, `tennis court`))
table(data$luxury_level)

# unisco le categorie 2, 3, 4:
data = data %>%
  mutate(luxury_level = case_when(
    luxury_level == "2" | luxury_level == "3" | luxury_level == "4" ~ "1+",
    TRUE ~ luxury_level),
    luxury_level = factor(luxury_level, levels = c("0", "1", "1+"), ordered = TRUE))
table(data$luxury_level)

### grafici:-------------------------------------------------------------------
library(gridExtra)

# grafico di selling_price:
sell = ggplot(data, aes(x = selling_price)) +
  geom_histogram(bins = 15, fill = "skyblue", color = "black") +
  labs(
    title = "Distribuzione di selling_price",
    x = "selling_price",
    y = "Frequenza"
  ) +
  theme_minimal()

# grafico di log(selling_price):
sell2 = ggplot(data, aes(x = log(selling_price))) +
  xlim(c(11, 15)) +
  geom_histogram(aes(y = ..density..), bins = 15, fill = "skyblue", color = "black") +
  stat_function(
    fun = dnorm,
    args = list(mean = mean(log(data$selling_price)), sd = sd(log(data$selling_price))),
    color = "blue", size = 1
  ) +
  labs(
    title = "Distribuzione di log(selling_price) con curva normale",
    x = "log(selling_price)",
    y = "Densità"
  ) +
  theme_minimal()

grid.arrange(sell, sell2, nrow = 1, ncol=2)

# scatterplot tra log(selling_price) e square_meters:
price_meters = ggplot(data, aes(x = square_meters, y = log(selling_price))) +
  xlim(c(0,500)) +
  ylim(c(11,15)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(
    title = "log(selling_price) vs square_meters",
    x = "square_meters",
    y = "log(selling_price)"
  ) +
  theme_minimal()

# scatterplot tra log(selling_price) e log(square_meters):
price_meters2 = ggplot(data, aes(x = log(square_meters), y = log(selling_price))) +
  ylim(c(11,15)) +
  geom_point(alpha = 0.5, color = "skyblue") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(
    title = "log(selling_price) vs log(square_meters)",
    x = "log(square_meters)",
    y = "log(selling_price)"
  ) +
  theme_minimal()

grid.arrange(price_meters, price_meters2, nrow = 1, ncol=2)

# boxplot per zone_cluster_hc:
zoneclust = ggplot(data, aes(x = zone_cluster_hc, y = log(selling_price))) +
  geom_boxplot(fill = "lightblue", color = "darkblue", outlier.alpha = 0.3) +
  labs(
    title = "Distribuzione di log(selling_price) per zone",
    x = "zone_cluster_hc",
    y = "log(selling_price)"
  ) +
  theme_minimal()

# boxplot per bathrooms_number:
bathnumb = ggplot(data, aes(x = bathrooms_number, y = log(selling_price))) +
  geom_boxplot(fill = "lightblue", color = "darkblue", outlier.alpha = 0.3) +
  labs(
    title = "Distribuzione di log(selling_price) per bagni",
    x = "bathrooms_number",
    y = "log(selling_price)"
  ) +
  theme_minimal()

grid.arrange(zoneclust, bathnumb, nrow = 1, ncol=2)

# creo un nuovo dataset con le modifiche:
write.csv(data.frame(data),
          "clean_train.csv",
          row.names = F)