# call 1: list data directory contents
library(readxl)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
excel_sheets(p)

# call 2: read readme sheet
rd <- read_excel(p, sheet = "Readme", col_names = FALSE)
dim(rd)
as.data.frame(rd) |> head(60)

# call 3: inspect county sheet raw structure
raw <- read_excel(p, sheet = "County", col_names = FALSE)
dim(raw)
raw |> slice(1:12) |> as.data.frame() |> head(12)

# call 4: inspect first rows of county sheet
library(tidyverse)
raw <- read_excel(p, sheet = "County", col_names = FALSE)
raw |> slice(1:15)

# call 5: load county sheet with headers
df <- read_excel(p, sheet = "County", na = c("", "NA"))
df
df |> count(`Data Year`, Quarter) |> arrange(desc(`Data Year`))
df |> count(FUEL_TYPE)

# call 6: check years/quarters and fuel types
df |> count(`Data Year`, Quarter) |> arrange(desc(`Data Year`))
df |> count(FUEL_TYPE)

# call 7: check county values and missingness
df |> pull(COUNTY) |> unique() |> sort()
df |> summarise(across(everything(), ~ sum(is.na(.))))

# call 8: inspect ZIP sheet 
z <- read_excel(p, sheet = "ZIP", n_max = 5)
z
z_full <- read_excel(p, sheet = "ZIP")
dim(z_full)
z_full |> summarise(across(everything(), ~ sum(is.na(.))))

# call x

# call x

#call 9: look for repeated headers or extra blocks 
## rows beyond the autofilter range (74977) — any second data block / header repeats?
raw2 <- read_excel(p, sheet = "County", col_names = FALSE)
raw2 |> filter(if_any(all_of(names(raw2)), ~ .x == "Data Year" | .x == "COUNTY")) 
raw2 |> slice(74975:74990)
tail(raw2, 3)

#call 10: compute 2026 ZEV sales by fuel type and quarter 
d26 <- df |> filter(`Data Year` == 2026)
d26 |> group_by(Quarter, FUEL_TYPE) |>
  summarise(n = sum(`Number of Vehicles`), .groups = "drop") |>
  pivot_wider(names_from = FUEL_TYPE, values_from = n)
d26 |> group_by(FUEL_TYPE) |>
  summarise(vehicles = sum(`Number of Vehicles`), models = n_distinct(MODEL)) |>
  add_row(FUEL_TYPE = "TOTAL", vehicles = sum(vehicles))

#call 11: totals, fuel-type shares, out-of-state, and check for non-ZEV fuel types 
tot <- d26 |> group_by(FUEL_TYPE) |>
  summarise(vehicles = sum(`Number of Vehicles`), models = n_distinct(MODEL), .groups = "drop")
tot
sum(tot$vehicles)
## share of each fuel type within ZEV total
tot |> mutate(pct = 100*vehicles/sum(vehicles))
## "Out Of State" rows
d26 |> group_by(COUNTY == "Out Of State") |>
  summarise(v = sum(`Number of Vehicles`), .groups="drop")
## sanity: does County sheet contain ANY non-ZEV fuel types anywhere in the file?
df |> distinct(FUEL_TYPE)
## and the ZIP sheet
read_excel(p, sheet="ZIP") |> distinct(FUEL_TYPE)

# call 12: check makes present in 2026 data 
## Are there non-light-duty vehicles (buses, trucks) in this data?
d26 |> count(MAKE, sort = TRUE) |> slice(1:25)
d26 |> distinct(MAKE) |> arrange(MAKE) |> pull() |> length()

# call 13: check maes, value anomalies, and duplicate keys 
d26 |> distinct(MAKE) |> arrange(MAKE)
## any negative / zero / non-integer / NA counts?
df |> summarise(neg = sum(`Number of Vehicles` < 0, na.rm=TRUE),
                zero = sum(`Number of Vehicles` == 0, na.rm=TRUE),
                na = sum(is.na(`Number of Vehicles`)),
                frac = sum(`Number of Vehicles` != round(`Number of Vehicles`), na.rm=TRUE),
                mx = max(`Number of Vehicles`, na.rm=TRUE))
## exact duplicate keys within 2026?
d26 |> count(`Data Year`, Quarter, COUNTY, FUEL_TYPE, MAKE, MODEL) |> filter(n > 1)

# call 14: annual context and 2026 breakdowns 
## Annual context + quarterly detail for 2026
df |> group_by(`Data Year`, FUEL_TYPE) |>
  summarise(v = sum(`Number of Vehicles`), .groups="drop") |>
  pivot_wider(names_from=FUEL_TYPE, values_from=v) |>
  mutate(Total = Electric + Hydrogen + PHEV) |>
  filter(`Data Year` >= 2023)
## 2026 excluding Out Of State
d26 |> filter(COUNTY != "Out Of State") |> group_by(FUEL_TYPE) |>
  summarise(v_instate = sum(`Number of Vehicles`), .groups="drop")
## 2026 quarterly, BEV+FCEV only vs incl PHEV
d26 |> group_by(Quarter) |>
  summarise(BEV = sum(`Number of Vehicles`*(FUEL_TYPE=="Electric")),
            FCEV = sum(`Number of Vehicles`*(FUEL_TYPE=="Hydrogen")),
            PHEV = sum(`Number of Vehicles`*(FUEL_TYPE=="PHEV")))

# call 15: check for denominator hints and fueel-type hygiene
## Is there any hint of a total-LDV denominator in the workbook text (Readme/drawings)?
txt <- raw2 |> mutate(across(everything(), as.character))
any(str_detect(unlist(txt), "(?i)total|light.duty|share|conventional|gasoline|hybrid electric"), na.rm=TRUE)
## fuel-type string hygiene
df |> distinct(FUEL_TYPE) |> mutate(nchar = nchar(FUEL_TYPE))
## PHEV make/model sanity: any BEV mislabeled?
d26 |> filter(FUEL_TYPE=="Electric") |> distinct(MODEL) |> slice(1:10)
d26 |> filter(FUEL_TYPE=="PHEV") |> distinct(MODEL) |> slice(1:10)
d26 |> filter(FUEL_TYPE=="Hydrogen") |> count(MAKE, MODEL, wt=`Number of Vehicles`)

# call x

# call 16: quarterly context and top models/counties
df |> filter(`Data Year` >= 2024) |>
  group_by(`Data Year`, Quarter) |>
  summarise(BEV = sum(`Number of Vehicles`*(FUEL_TYPE=="Electric")),
            FCEV = sum(`Number of Vehicles`*(FUEL_TYPE=="Hydrogen")),
            PHEV = sum(`Number of Vehicles`*(FUEL_TYPE=="PHEV")),
            Total = sum(`Number of Vehicles`), .groups="drop")
## top models / counties 2026 for color
d26 |> group_by(MAKE, MODEL) |> summarise(v=sum(`Number of Vehicles`), .groups="drop") |>
  slice_max(v, n=8)
d26 |> group_by(COUNTY) |> summarise(v=sum(`Number of Vehicles`), .groups="drop") |>
  slice_max(v, n=6)