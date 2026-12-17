# =====================================================================================================
# HSG campus in the United States: data preparation
# Group 5, Turning Geographic Information into Business Insights, University of St.Gallen, December 2026
#
# Builds data/msa_dataset.csv: one row per Metropolitan Statistical Area (MSA) with the population
# (constraint C1) and the raw values of the seven factors F1 to F7.
#
# You only need this script to rebuild the data set from the downloads. The finished file is already in
# data/, so 02_analysis.R runs without it. The downloads (about 50 MB, shared as the separate file
# HSG_US_Campus_R_raw_data.zip) belong in data/raw/; their sources are listed in data/SOURCES.csv.
#
# How to run it: open HSG_US_Campus.Rproj in RStudio, open this file, and run it block by block from
# top to bottom (Ctrl/Cmd + Enter). The whole script takes about 15 seconds.
# Packages (install once): install.packages(c("dplyr", "readr", "readxl"))
#
# Blocks
#    0  Packages and helpers
#    1  The 387 MSAs and their counties
#    2  C1 Population
#    3  Reference point for distances
#    4  F1 Innovation index
#    5  F2 Corporate ecosystem (location quotient)
#    6  F3 HSG partner universities
#    7  F4 Student market (bachelor's degrees)
#    8  F5 Airport accessibility
#    9  F6 Academic ecosystem (AACSB schools)
#   10  F7 Economic potential (GDP)
#   11  Save
# =====================================================================================================


# 0  Packages and helpers ------------------------------------------------------------------------------

library(dplyr)     # filter, mutate, joins, summaries
library(readr)     # reads CSV files
library(readxl)    # reads Excel files

raw <- "data/raw"

# Reads a CSV file with every column as text, so that codes such as "01001" keep their leading zeros.
# Numbers are converted with as.numeric() where they are needed. For a file inside a zip archive,
# pass unz(zip file, file name).
read_text_csv <- function(file, encoding = "UTF-8") {
  read_csv(file, col_types = cols(.default = col_character()), locale = locale(encoding = encoding),
           name_repair = "minimal", progress = FALSE)
}

# Straight-line (great-circle) distance in km from every point 1 (rows) to every point 2 (columns)
distance_km <- function(lon1, lat1, lon2, lat2) {
  rad <- pi / 180
  a <- outer(lat1 * rad, lat2 * rad, function(p1, p2) sin((p2 - p1) / 2)^2) +
       outer(cos(lat1 * rad), cos(lat2 * rad)) *
       outer(lon1 * rad, lon2 * rad, function(l1, l2) sin((l2 - l1) / 2)^2)
  2 * 6371 * asin(pmin(sqrt(a), 1))
}


# 1  The 387 MSAs and their counties ---------------------------------------------------------------------
# Census Bureau delineation file of July 2023: one row per county, with the MSA it belongs to.
# fips = five-digit county code (state + county). Puerto Rico (state 72) is left out.

counties <- read_excel(file.path(raw, "census/list1_2023.xlsx"), skip = 2)
names(counties) <- c("cbsa", "mdiv", "csa", "name", "type", "mdiv_title", "csa_title",
                     "county_name", "state_name", "st", "co", "central")
counties <- counties %>%
  filter(!is.na(cbsa), !is.na(st)) %>%                        # drops the notes below the table
  filter(type == "Metropolitan Statistical Area", st != "72") %>%
  mutate(fips = paste0(st, co)) %>%
  select(cbsa, name, fips)

msa <- counties %>% distinct(cbsa, name)
nrow(msa)                                   # 387


# 2  C1 Population ---------------------------------------------------------------------------------------
# Census Bureau population estimates for 1 July 2025.

population <- read_text_csv(file.path(raw, "census/cbsa-est2025-alldata.csv"), encoding = "latin1") %>%
  filter(LSAD == "Metropolitan Statistical Area") %>%
  transmute(cbsa = CBSA, pop = as.numeric(POPESTIMATE2025))

msa <- msa %>% left_join(population, by = "cbsa")
sum(msa$pop >= 1e6)                         # 56 MSAs have at least 1 million inhabitants


# 3  Reference point for distances -----------------------------------------------------------------------
# All distances are measured from one point per MSA: the center of population (Census 2020) of its most
# populous county.

county_pop <- read_text_csv(file.path(raw, "census/co-est2025-alldata.csv"), encoding = "latin1") %>%
  filter(SUMLEV == "050") %>%                                 # 050 = county rows
  transmute(fips = paste0(STATE, COUNTY), county_title = CTYNAME, county_pop = as.numeric(POPESTIMATE2025))

reference <- counties %>%
  left_join(county_pop, by = "fips") %>%
  arrange(desc(county_pop)) %>%
  group_by(cbsa) %>%
  slice(1) %>%                                                # the most populous county of each MSA
  ungroup() %>%
  select(cbsa, ref_fips = fips)

# Connecticut replaced its counties with planning regions in 2022, but the centers of population still
# use the old counties. The five Connecticut MSAs get the old county of their main city.
connecticut <- c("25540" = "09003", "14860" = "09001", "35300" = "09009", "47930" = "09009", "35980" = "09011")
reference <- reference %>%
  mutate(ref_fips = ifelse(cbsa %in% names(connecticut), unname(connecticut[cbsa]), ref_fips))

centers <- read_text_csv(file.path(raw, "census/CenPop2020_Mean_CO.txt")) %>%
  transmute(ref_fips = paste0(STATEFP, COUNTYFP), ref_lat = as.numeric(LATITUDE), ref_lon = as.numeric(LONGITUDE))

msa <- msa %>%
  left_join(reference, by = "cbsa") %>%
  left_join(centers, by = "ref_fips")
sum(is.na(msa$ref_lat))                     # 0: every MSA has a reference point


# 4  F1 Innovation index -----------------------------------------------------------------------------------
# StatsAmerica Innovation Intelligence Index (2023 release), headline index (code hi01), used as published.
# The index uses the MSA list of 2018: 18 newer or redefined MSAs have no value (none of the 56 large ones).

innovation <- read_text_csv(unz(file.path(raw, "statsamerica/Innovation-Intelligence.zip"),
                                "Innovation Intelligence - Index Values - Metros.csv"), encoding = "latin1")
names(innovation) <- c("time_id", "geo_id", "geo_name", "code", "label", "value")
innovation <- innovation %>%
  filter(code == "hi01") %>%
  transmute(cbsa = substr(geo_id, 2, 6), ii3 = as.numeric(value))

# Three MSAs only changed their code between 2018 and 2023 (Cleveland, Lexington Park, The Villages)
new_code <- c("17460" = "17410", "15680" = "30500", "45540" = "48680")
innovation <- innovation %>%
  mutate(cbsa = ifelse(cbsa %in% names(new_code), unname(new_code[cbsa]), cbsa))

msa <- msa %>% left_join(innovation, by = "cbsa")
sum(is.na(msa$ii3))                         # 18


# 5  F2 Corporate ecosystem (location quotient) ------------------------------------------------------------
# Location quotient = share of private jobs in finance and insurance (NAICS 52) plus professional,
# scientific and technical services (NAICS 54) in the MSA, divided by the same share in the whole US.
# 1 = US average. Data: BLS Quarterly Census of Employment and Wages (QCEW), annual averages 2025,
# by county, summed to MSAs. Industry code 10 = all industries.

read_qcew <- function(year, industry) {
  read_text_csv(sprintf("%s/bls/qcew_%d_%s.csv", raw, year, industry)) %>%
    transmute(fips = area_fips, own_code, industry = industry, emp = as.numeric(annual_avg_emplvl),
              suppressed = disclosure_code %in% "N")        # "N" = BLS does not publish the value
}
qcew_2025 <- bind_rows(read_qcew(2025, "10"), read_qcew(2025, "52"), read_qcew(2025, "54"))
qcew_2024 <- bind_rows(read_qcew(2024, "52"), read_qcew(2024, "54"))

private        <- qcew_2025 %>% filter(own_code == "5") %>% select(fips, industry, emp, suppressed)   # 5 = private sector
published_2024 <- qcew_2024 %>% filter(own_code == "5", !suppressed) %>% select(fips, industry, emp_2024 = emp)

# US share of the two industries in private employment
us       <- private %>% filter(fips == "US000")
us_share <- sum(us$emp[us$industry != "10"]) / us$emp[us$industry == "10"]

# One row per county of an MSA and industry. BLS suppresses some county values to protect single firms:
#   a suppressed 2025 value of NAICS 52 or 54 is replaced with the published 2024 value of that county;
#   if 2024 is suppressed too, the value is unknown and counts as 0.
county_jobs <- expand.grid(fips = counties$fips, industry = c("10", "52", "54"), stringsAsFactors = FALSE) %>%
  left_join(private, by = c("fips", "industry")) %>%
  mutate(suppressed = suppressed | is.na(emp), emp = ifelse(is.na(emp), 0, emp)) %>%
  left_join(published_2024, by = c("fips", "industry")) %>%
  mutate(filled  = suppressed & industry != "10" & !is.na(emp_2024),
         unknown = suppressed & industry != "10" & is.na(emp_2024),
         emp     = ifelse(filled, emp_2024, emp))

# A few small counties have a suppressed private total: use all covered jobs (own_code 0) minus
# government jobs (own_codes 1 to 3) instead.
private_total <- qcew_2025 %>%
  filter(industry == "10", own_code %in% c("0", "1", "2", "3")) %>%
  group_by(fips) %>%
  summarise(estimate = max(0, sum(emp[own_code == "0"]) - sum(emp[own_code != "0"])))
county_jobs <- county_jobs %>%
  left_join(private_total, by = "fips") %>%
  mutate(emp = ifelse(industry == "10" & suppressed & !is.na(estimate), estimate, emp))

# Sum to MSAs. unknown_share = share of the MSA's jobs in counties where a value stayed unknown.
# If that is more than half of the MSA, the location quotient would be far too low and is set to missing
# (8 small MSAs, none of the 56 large ones).
location_quotient <- county_jobs %>%
  left_join(counties %>% select(fips, cbsa), by = "fips") %>%
  group_by(fips) %>%
  mutate(county_unknown = any(unknown)) %>%
  group_by(cbsa) %>%
  summarise(emp_total     = sum(emp[industry == "10"]),
            emp_fin_prof  = sum(emp[industry != "10"]),
            unknown_share = sum(emp[industry == "10" & county_unknown]) / emp_total) %>%
  mutate(lq_fin_prof = (emp_fin_prof / emp_total) / us_share,
         lq_fin_prof = ifelse(unknown_share > 0.5, NA, lq_fin_prof))

msa <- msa %>% left_join(location_quotient %>% select(cbsa, lq_fin_prof, emp_fin_prof, emp_total), by = "cbsa")
sum(is.na(msa$lq_fin_prof))                 # 8


# 6  F3 HSG partner universities -----------------------------------------------------------------------------
# The 24 US partner universities from HSG's public partner list, with the coordinates of their campus
# (IPEDS). A partner at distance d counts as exp(-d / 100 km): 1 at 0 km, 0.37 at 100 km, 0.14 at 200 km.

partners <- read_text_csv(file.path(raw, "hsg/hsg_partners_geocoded.csv"))
nrow(partners)                              # 24

d_partners <- distance_km(msa$ref_lon, msa$ref_lat, as.numeric(partners$lon), as.numeric(partners$lat))
msa$partner_acc      <- rowSums(exp(-d_partners / 100))
msa$n_partners_200km <- rowSums(d_partners <= 200)


# 7  F4 Student market (bachelor's degrees) -----------------------------------------------------------
# IPEDS: bachelor's degrees (award level 5) awarded by all active, degree-granting institutions in the
# MSA, all fields (CIP code 99), first majors, mean of the three years 2022 to 2024.

directory <- read_text_csv(unz(file.path(raw, "ipeds/HD2024.zip"), "HD2024.csv"))

institutions <- directory %>%
  filter(CYACTIVE == "1", DEGGRANT == "1", as.numeric(LATITUDE) != 0) %>%
  select(unitid = UNITID, cbsa = CBSA)

read_completions <- function(year) {
  zip   <- sprintf("%s/ipeds/C%d_A.zip", raw, year)
  files <- unzip(zip, list = TRUE)$Name
  file  <- c(grep("_rv", files, ignore.case = TRUE, value = TRUE), files)[1]    # the revised file if there is one
  read_text_csv(unz(zip, file)) %>%
    filter(as.numeric(AWLEVEL) == 5, CIPCODE == "99", MAJORNUM == "1") %>%    # the 2022 file writes level 5 as "05"
    transmute(unitid = UNITID, degrees = as.numeric(CTOTALT))
}

bachelors <- bind_rows(read_completions(2022), read_completions(2023), read_completions(2024)) %>%
  group_by(unitid) %>%
  summarise(bachelors = sum(degrees) / 3) %>%                 # mean of the three years
  inner_join(institutions, by = "unitid") %>%
  group_by(cbsa) %>%
  summarise(bachelors = sum(bachelors))

msa <- msa %>%
  left_join(bachelors, by = "cbsa") %>%
  mutate(bachelors = ifelse(is.na(bachelors), 0, bachelors))


# 8  F5 Airport accessibility --------------------------------------------------------------------------------
# Distance to the nearest commercial airport with at least 10,000 passenger boardings in 2025 (FAA).
# The boardings file has no coordinates; they come from the FAA airport data (NASR, APT_BASE.csv).

airports <- read_excel(file.path(raw, "faa/arp-cy2025-commercial-service-enplanements.xlsx"))
names(airports) <- c("rank", "ro", "st", "locid", "city", "airport_name", "sl", "hub", "boardings", "boardings_2024", "change")
airports <- airports %>%
  mutate(boardings = suppressWarnings(as.numeric(boardings))) %>%     # the notes below the table become NA
  filter(!is.na(boardings), boardings >= 10000)

coordinates <- read_text_csv(unz(file.path(raw, "faa/26_Nov_2026_APT_CSV.zip"), "APT_BASE.csv"), encoding = "latin1") %>%
  filter(SITE_TYPE_CODE == "A") %>%                                    # A = airport
  transmute(locid = ARPT_ID, lat = as.numeric(LAT_DECIMAL), lon = as.numeric(LONG_DECIMAL)) %>%
  distinct(locid, .keep_all = TRUE)

airports <- airports %>% left_join(coordinates, by = "locid")
sum(is.na(airports$lat))                    # 0: every airport has coordinates

msa$airport_km <- apply(distance_km(msa$ref_lon, msa$ref_lat, airports$lon, airports$lat), 1, min)


# 9  F6 Academic ecosystem (AACSB schools) -----------------------------------------------------------------
# AACSB list of accredited business schools (aacsb.edu/accredited, read on 5 December 2026), noted by
# state and city: "CA: Los Angeles*4; Fresno; ..." means four schools in Los Angeles and one in Fresno.
# A city is placed in the MSA that most IPEDS institutions of that city and state belong to.
# Cities that IPEDS does not list are placed by hand (aacsb_city_fixes.csv).

lines <- readLines(file.path(raw, "aacsb/aacsb_us_schools_by_city.txt"), encoding = "UTF-8")
lines <- lines[!grepl("^#", lines) & nzchar(lines)]

schools <- bind_rows(lapply(lines, function(line) {
  entries <- trimws(strsplit(sub("^[A-Z]{2}: ", "", line), ";")[[1]])
  data.frame(st   = substr(line, 1, 2),
             city = sub("\\*.*", "", entries),
             n    = as.numeric(ifelse(grepl("\\*", entries), sub(".*\\*", "", entries), "1")))
}))
sum(schools$n)                              # 557 schools

# City names are compared in lower case, without dots and hyphens ("St. Louis" = "st louis")
city_key <- function(city, st) paste(gsub("-", " ", gsub(".", "", tolower(trimws(city)), fixed = TRUE)), st)

city_to_msa <- directory %>%
  filter(as.numeric(CBSA) > 0) %>%
  mutate(key = city_key(CITY, STABBR), position = row_number()) %>%
  group_by(key, cbsa = CBSA) %>%
  summarise(n = n(), position = min(position), .groups = "drop") %>%
  arrange(key, desc(n), position) %>%                         # most institutions first
  distinct(key, .keep_all = TRUE)

fixes <- read_text_csv(file.path(raw, "aacsb/aacsb_city_fixes.csv")) %>%
  transmute(st, city, cbsa_fix = cbsa, fixed = TRUE)          # no code in the file = the city is in no MSA

schools <- schools %>%
  mutate(cbsa = city_to_msa$cbsa[match(city_key(city, st), city_to_msa$key)]) %>%
  left_join(fixes, by = c("st", "city")) %>%
  mutate(cbsa = ifelse(is.na(fixed), cbsa, cbsa_fix))

schools_per_msa <- schools %>%
  group_by(cbsa) %>%
  summarise(aacsb = sum(n))

msa <- msa %>%
  left_join(schools_per_msa, by = "cbsa") %>%
  mutate(aacsb = ifelse(is.na(aacsb), 0, aacsb))
sum(msa$aacsb)                              # 482 of the 557 schools lie in one of the 387 MSAs


# 10  F7 Economic potential (GDP) ----------------------------------------------------------------------------
# BEA gross domestic product by county 2024 in current dollars (table CAGDP1, line 3, in thousands),
# summed to MSAs, because BEA no longer publishes MSA totals.

# (R warns about "parsing issues" here: these are the four lines of notes at the end of the BEA file.)
gdp_county <- read_text_csv(unz(file.path(raw, "bea/CAGDP1.zip"), "CAGDP1__ALL_AREAS_2001_2024.csv"), encoding = "latin1") %>%
  filter(LineCode == "3") %>%
  transmute(fips = GeoFIPS, area = GeoName, gdp_thousand = suppressWarnings(as.numeric(`2024`)))   # "(D)" = not published -> NA

# BEA reports some Virginia counties together with their independent cities, and Maui with Kalawao,
# under a combined code (519xx, 15901). The combined value goes to the first-named county.
combined <- gdp_county %>%
  filter(grepl("^519|^15901", fips)) %>%
  mutate(state = substr(fips, 1, 2), county_title = paste(trimws(sub("[,+].*", "", area)), "County")) %>%
  left_join(county_pop %>% transmute(state = substr(fips, 1, 2), county_title, county_fips = fips),
            by = c("state", "county_title")) %>%
  transmute(fips = county_fips, gdp_thousand)

gdp_county <- bind_rows(gdp_county %>% filter(!grepl("^519|^15901", fips)) %>% select(fips, gdp_thousand), combined)

gdp <- counties %>%
  left_join(gdp_county, by = "fips") %>%
  group_by(cbsa) %>%
  summarise(gdp = sum(gdp_thousand, na.rm = TRUE) * 1000)     # in dollars

msa <- msa %>% left_join(gdp, by = "cbsa")


# 11  Save ---------------------------------------------------------------------------------------------------
# city = short name of the MSA: the first principal city ("New York-Newark-Jersey City, NY-NJ" -> "New York")

msa <- msa %>%
  mutate(city = sub("[-,/].*", "", name)) %>%
  arrange(cbsa) %>%
  select(cbsa, name, city, ref_lon, ref_lat, pop,
         ii3, lq_fin_prof, partner_acc, bachelors, airport_km, aacsb, gdp,     # F1 to F7
         n_partners_200km, emp_fin_prof, emp_total)

summary(msa)
write.csv(msa, "data/msa_dataset.csv", row.names = FALSE)
