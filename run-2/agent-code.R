# Code the run 2 agent (qwen3) ran, in order, copied from run-2/conversation.json.
# Local paths were replaced with relative paths. Shell calls are comments.

# call 1: ls: data

# call 2: ls: .

# call 3: executeCode: List sheets in the Excel file
library(readxl)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
sheet_info <- excel_sheets(p)
sheet_info

# call 4: executeCode: Read the Readme sheet
library(readxl)
library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
rd <- read_excel(p, sheet = "Readme", col_names = FALSE)
dim(rd)
rd |> slice_head(n = 60)

# call 5: executeCode: Peek at raw County sheet top rows
library(readxl)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
raw <- read_excel(p, sheet = "County", col_names = FALSE, n_max = 15)
dim(raw)
as.data.frame(raw) |> head(15)

# call 6: executeCode: Load County sheet fully and inspect structure  [last line errored]
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
df <- read_excel(p, sheet = "County", skip = 1,
                 col_names = c("year","quarter","county","fuel_type","make","model","n"))
df <- mutate(df, across(c(county, fuel_type, make, model), ~trimws(.x)))
glimpse(df)
cat("rows:", nrow(df), "\n")
cat("NA rows (all cols):", sum(if_all(df, is.na)), "\n")
summarise(df, across(everything(), ~sum(is.na(.x))))

# call 7: executeCode: Check missingness, categories, year coverage
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
df <- read_excel(p, sheet = "County", skip = 1,
                 col_names = c("year","quarter","county","fuel_type","make","model","n"))
df <- mutate(df, across(c(county, fuel_type, make, model), ~trimws(.x)))

colSums(is.na(df))
cat("--- unique fuel_type ---\n"); print(table(df$fuel_type, useNA="ifany"))
cat("--- unique county (n=", length(unique(df$county)), ") ---\n")
print(sort(unique(df$county)))
cat("--- make n=", length(unique(df$make)), " model n=", length(unique(df$model)), " ---\n")
cat("--- year range ---\n"); print(range(df$year, na.rm=TRUE)); print(table(df$year))

# call 8: executeCode: Verify row granularity, key uniqueness, quarter coverage
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
df <- read_excel(p, sheet = "County", skip = 1,
                 col_names = c("year","quarter","county","fuel_type","make","model","n"))
df <- mutate(df, across(c(county, fuel_type, make, model), ~trimws(.x)))

# granularity check: is (year,quarter,county,fuel_type,make,model) unique?
key <- df |> select(year, quarter, county, fuel_type, make, model)
cat("rows:", nrow(df), " unique keys:", n_distinct(key), "\n")
cat("dup key rows:", nrow(df) - n_distinct(key), "\n")

# does any (make,model) span multiple fuel types? (would break 'model = one fuel type')
fm <- df |> distinct(make, model, fuel_type)
print(fm |> count(make, model) |> filter(n > 1))

# check n vector properties
cat("min n:", min(df$n), " max n:", max(df$n), " any non-integer:", any(df$n != round(df$n)), "\n")

# quarters present in 2026
print(df |> filter(year == 2026) |> count(quarter))
# quarter coverage per year (last 4 years)
print(df |> filter(year >= 2023) |> distinct(year, quarter) |> arrange(year, quarter))

# call 9: executeCode: Inspect ZIP sheet and full Readme text
library(readxl)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
z <- read_excel(p, sheet = "ZIP", col_names = FALSE, n_max = 8)
as.data.frame(z)
cat("=== full readme text ===\n")
rd <- read_excel(p, sheet = "Readme", col_names = FALSE)
for (i in seq_len(nrow(rd))) cat(i, ": ", rd[[1]][i], "\n", sep="")

# call 10: executeCode: Compute 2026 ZEV totals by fuel type
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
df <- read_excel(p, sheet = "County", skip = 1,
                 col_names = c("year","quarter","county","fuel_type","make","model","n"))
df <- mutate(df, across(c(county, fuel_type, make, model), ~trimws(.x)))

cat("=== 2026 (Q1+Q2) totals by fuel type ===\n")
t26 <- df |> filter(year == 2026) |> group_by(fuel_type) |>
  summarise(vehicles = sum(n), rows = n(), models = n_distinct(paste(make, model))) |>
  arrange(desc(vehicles))
print(t26); print(summarise(t26, total = sum(vehicles)))

cat("\n=== by quarter x fuel type ===\n")
print(df |> filter(year == 2026) |> count(quarter, fuel_type, wt = n))

cat("\n=== 'Out Of State' contribution, 2026 ===\n")
print(df |> filter(year == 2026) |> group_by(oos = county == "Out Of State") |>
        summarise(vehicles = sum(n)))

cat("\n=== annual totals, all years (sanity check scale) ===\n")
print(df |> group_by(year) |> summarise(vehicles = sum(n)))

cat("\n=== annual totals 2025 by fuel type ===\n")
print(df |> filter(year == 2025) |> count(fuel_type, wt = n))

# call 11: executeCode: List 2026 make/model combos to check for heavy-duty vehicles
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
df <- read_excel(p, sheet = "County", skip = 1,
                 col_names = c("year","quarter","county","fuel_type","make","model","n"))
df <- mutate(df, across(c(county, fuel_type, make, model), ~trimws(.x)))

cat("=== all make/model present in 2026, ranked by units (looking for heavy-duty) ===\n")
mm <- df |> filter(year == 2026) |> group_by(make, model, fuel_type) |>
  summarise(units = sum(n), .groups = "drop") |> arrange(desc(units))
print(mm, n = 200)
cat("n make-model-fuel combos in 2026:", nrow(mm), "\n")

# call 12: executeCode: Cross-check County totals against ZIP totals by year/quarter/fuel
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
zp <- read_excel(p, sheet = "ZIP", skip = 1,
      col_names = c("year","quarter","zip","fuel_type","n"))
cat("ZIP rows:", nrow(zp), " county rows:", nrow(cu), "\n")

a <- cu |> group_by(year, quarter, fuel_type) |> summarise(tot_county = sum(n), .groups="drop")
b <- zp |> group_by(year, quarter, fuel_type) |> summarise(tot_zip = sum(n), .groups="drop")
cmp <- full_join(a, b, by=c("year","quarter","fuel_type")) |> mutate(diff = tot_county - tot_zip)
print(cmp |> filter(!is.na(diff) & diff != 0), n = 30)
cat("max |diff|:", max(abs(cmp$diff), na.rm=TRUE), " n cells:", nrow(cmp), "\n")
cat("grand totals -> County:", sum(cu$n), " ZIP:", sum(zp$n), "\n")
cat("ZIP sheet has no make/model => sheet granularity differs; both are counts of vehicles\n")

# cross-check 2026 specifically
print(cmp |> filter(year == 2026))

# call 13: executeCode: Scan for heavy-duty models and inspect largest cells
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, across(c(county, fuel_type, make, model), ~trimws(.x)))
# look for plausible heavy-duty / commercial models across ALL years
pat <- "semi|brighthire|brightdrop|promaster|e-transit|esprinter|transit|box|truck|4000|eStar|Workhorse|Modee|Volvo FN|F-650|freightliner|nho|nr"
mm <- cu |> distinct(make, model)
print(mm |> filter(grepl(pat, paste(make, model), ignore.case = TRUE)))
cat("\n--- hydrogen models ---\n"); print(cu |> filter(fuel_type=="Hydrogen") |> distinct(make, model))
cat("\n--- PHEV makes count ---\n"); print(cu |> filter(fuel_type=="PHEV") |> distinct(make) |> pull())
cat("\n--- top 15 rows by n, all years (are big values plausible model-level?) ---\n")
print(cu |> slice_max(n, n = 15))

# call 14: executeCode: Check for hidden worksheets in the workbook
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
# any hidden/veryHidden sheets? inspect workbook xml directly
td <- tempdir(); fl <- file.path(td, "wb"); unzip(p, exdir = fl)
wx <- readLines(file.path(fl, "xl", "workbook.xml"), warn = FALSE)
sheets <- regmatches(wx, gregexpr("<sheet [^>]*/>", wx))[[1]]
cat(sheets, sep = "\n")
cat("\n--- defined names / autofilters present? ---\n")
cat(length(list.files(file.path(fl,"xl","worksheets"))), "worksheet xml files\n")

# call 15: executeCode: Verify no total rows, check van models in 2026
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, across(c(county, fuel_type, make, model), ~trimws(.x)))
cat("tail of County sheet (last 6 rows):\n"); print(slice(cu, -1:-6))
cat("\nAny fuel type outside Electric/Hydrogen/PHEV?",
    any(!cu$fuel_type %in% c("Electric","Hydrogen","PHEV")), "\n")
cat("Any all-NA or note rows?", sum(is.na(cu$year)|is.na(cu$n)), "\n")
cat("distinct year-quarter cells:", nrow(distinct(cu, year, quarter)), "\n")
cat("any total/subtotal-looking make or model:",
    any(grepl("total|all|other|sum", tolower(c(cu$make, cu$model)))), "\n")

cat("\n=== 2026 commercial-look-alike vans, units ===\n")
print(cu |> filter(year==2026, grepl("Transit|Zevo|ProMaster|Sprinter|Cybertruck", model, ignore.case=TRUE))
        |> group_by(make, model, fuel_type) |> summarise(units=sum(n), .groups="drop") |> arrange(desc(units)))

# call 16: executeCode: Inspect tail properly and find total-like labels
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, across(c(county, fuel_type, make, model), ~trimws(.x)))
cat("last 5 rows:\n"); print(tail(cu, 5))

bad <- cu[grepl("total|all |^all$|other|sum", tolower(cu$make)) | grepl("total|other|sum", tolower(cu$model)), ]
cat("\nrows matching total-like labels:", nrow(bad), "\n")
print(distinct(bad, make, model) |> slice_head(n = 25))

# call 17: bash: Locate unzipped worksheet xml files
#   [Local temporary directory search omitted]

# call 18: bash: Unzip xlsx and inspect workbook.xml for hidden sheets
#   [Local workbook extraction omitted]
#   import re
#   s=open('wb/xl/workbook.xml').read()
#   for m in re.findall(r'<sheet [^>]*>', s): print(m)
#   print('--- definedNames ---')
#   for m in re.findall(r'<definedName[^>]*>[^<]*</definedName>', s): print(m[:200])
#   "

# call 19: webfetch: https://www.energy.ca.gov/data-reports/data-collect/zero-emission-vehicle-and-infrastructure-statistics  [HTTP 404]

# call 20: executeCode: Verify n semantics and get 2026 breakdowns  [errored partway]
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, across(c(county, fuel_type, make, model), ~trimws(.x)))
cat("largest single cells:\n")
print(cu |> slice_max(n, n = 5))
cat("\nrow n=1 share of rows:", mean(cu$n == 1), " share of vehicles:", sum(cu$n[cu$n==1])/sum(cu$n), "\n")
cat("mean n:", mean(cu$n), "\n")

cat("\n=== 2026 by fuel type x make (top) ===\n")
print(cu |> filter(year==2026) |> group_by(fuel_type) |>
  slice_max(order_by = n, n = 100000) |>
  group_by(fuel_type, make) |> summarise(units=sum(n), .groups="last") |>
  slice_max(units, n = 6) |> arrange(fuel_type, desc(units)))

cat("\n=== 2026 top models ===\n")
print(cu |> filter(year==2026) |> group_by(make, model, fuel_type) |>
  summarise(units=sum(n), .groups="drop") |> slice_max(units, n=10))

# call 21: webfetch: https://www.energy.ca.gov/data-reports/data-collect/zev-and-infrastructure-statistics  [HTTP 404]

# call 22: webfetch: https://www.google.com/search?q=California+Energy+Commission+ZEV+dashboard+%22light-duty%22+new+vehicle+sales+share+PHEV+definition

# call 23: webfetch: https://duckduckgo.com/html/?q=California+Energy+Commission+zevstats+%22new+light-duty+vehicle+sales%22+total+data+download

# call 24: webfetch: https://www.energy.ca.gov/zevstats

# call 25: executeCode: List 2026 models with units, largest and smallest
library(readxl); library(dplyr)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet = "County", skip = 1,
      col_names = c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, across(c(county, fuel_type, make, model), ~trimws(.x)))
mm <- cu |> filter(year==2026) |> group_by(make, model, fuel_type) |>
  summarise(units=sum(n), .groups="drop") |> arrange(desc(units))
options(width=110)
print(mm |> slice_head(n=40), n=40)
cat("\n--- smallest-unit models in 2026 (possible HD/commercial/niche) ---\n")
print(mm |> slice_tail(n=25), n=25)

# call 26: webfetch: https://www.energy.ca.gov/data-reports/energy-almanac/zero-emission-vehicle-and-infrastructure-statistics-collection/new-zev

# call 27: webfetch: https://www.energy.ca.gov/data-reports/energy-almanac/zero-emission-vehicle-and-infrastructure-statistics-collection/light-duty-vehicle-population-california  [HTTP 404]

# call 28: webfetch: https://www.energy.ca.gov/files/zev-and-infrastructure-stats-data

# call 29: bash: Download the companion LDV sales and shares file
#   cd data && curl -sSL --max-time 60 -o ldv.xlsx "https://www.energy.ca.gov/filebrowser/download/10035" && ls -l ldv.xlsx && file ldv.xlsx

# call 30: executeCode: Inspect sheets of companion LDV file
library(readxl); library(dplyr); options(width=120)
f <- "data/ldv.xlsx"
excel_sheets(f)
for (s in excel_sheets(f)) {
  d <- read_excel(f, sheet = s, col_names = FALSE, n_max = 6)
  cat("\n=====", s, "=====\n"); print(as.data.frame(d))
}

# call 31: executeCode: Analyze companion file and reconcile with County sheet
library(readxl); library(dplyr); options(width=120)
f <- "data/ldv.xlsx"
ld <- read_excel(f, sheet = "Data", skip = 1,
     col_names = c("year","quarter","county","zev","total_ldv","share"))
ld <- mutate(ld, county = trimws(county))
cat("rows:", nrow(ld), "\n"); print(colSums(is.na(ld)))
cat("\n--- 2026 quarters present ---\n"); print(table(ld$year, ld$quarter))
cat("\n--- 2026 statewide sums ---\n")
s26 <- ld |> filter(year == 2026) |> group_by(quarter) |>
  summarise(zev = sum(zev), total = sum(total_ldv), share = sum(zev)/sum(total), .groups="drop")
print(s26)
print(ld |> filter(year==2026) |> summarise(zev=sum(zev), total=sum(total_ldv), share=sum(zev)/sum(total)))
cat("\n--- 'Out Of State' rows in companion? ---\n")
print(ld |> filter(year==2026, county=="Out Of State") |> summarise(zev=sum(zev), total=sum(total_ldv), rows=n()))
cat("\n--- does companion ZEV Sales match our County sheet? (2026, per county) ---\n")
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet="County", skip=1, col_names=c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, county = trimws(county))
a <- cu |> filter(year==2026) |> group_by(county) |> summarise(zev_ours=sum(n), .groups="drop")
b <- ld |> filter(year==2026) |> group_by(county) |> summarise(zev_comp=sum(zev), .groups="drop")
j <- full_join(a,b,by="county") |> mutate(diff = zev_ours - zev_comp)
print(j |> arrange(desc(abs(coalesce(diff,0)))) |> slice_head(n=12))
cat("sum ours:", sum(j$zev_ours, na.rm=TRUE), " sum companion:", sum(j$zev_comp, na.rm=TRUE), "\n")

# call 32: executeCode: Compute final answers with reconciliation and context
library(readxl); library(dplyr); options(width=120)
f <- "data/ldv.xlsx"
ld <- read_excel(f, sheet="Data", skip=1, col_names=c("year","quarter","county","zev","total_ldv","share"))
ld <- mutate(ld, county = trimws(county))

# is companion share column just zev/total?
chk <- ld |> mutate(calc = zev/total_ldv) |> summarise(max_abs_diff = max(abs(share - calc), na.rm=TRUE))
cat("companion share column == zev/total, max abs diff:", chk$max_abs_diff, "\n\n")

# --- FINAL: numerator from the local County sheet (data as of Jun 30 2026 = 2026 Q1+Q2)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet="County", skip=1, col_names=c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, county = trimws(county))
num <- cu |> filter(year==2026) |> summarise(zev=sum(n))
denom <- ld |> filter(year==2026, quarter %in% c(1,2)) |>
  summarise(ldv=sum(total_ldv), zev_comp=sum(zev))
cat("=== Q1: 2026 YTD (Q1+Q2) ZEV sales from County sheet ===\n")
print(cu |> filter(year==2026) |> group_by(fuel_type) |>
        summarise(vehicles=sum(n), pct_of_zev=100*sum(n)/sum(cu$n[cu$year==2026])) |> arrange(desc(vehicles)))
print(num)

cat("\n=== Q2: ZEV share of new LDV sales, 2026 Q1+Q2 ===\n")
cat("numerator (local file, 2026 Q1+Q2):", num$zev, "\n")
cat("denominator (CEC companion file, 2026 Q1+Q2):", denom$ldv, "\n")
cat("companion's own ZEV for same 2 quarters:", denom$zev_comp, "\n")
cat(sprintf("share (local numerator / companion denom) = %.1f%%\n", 100*num$zev/denom$ldv))
cat(sprintf("share (companion numerator/denom, i.e. CEC's own) = %.1f%%\n", 100*denom$zev_comp/denom$ldv))
cat(sprintf("BEV-only share = %.1f%%\n", 100*sum(cu$n[cu$year==2026 & cu$fuel_type=="Electric"])/denom$ldv))

# per-quarter shares, and excluding Out Of State
cat("\nper-quarter (companion-consistent):\n")
print(ld |> filter(year==2026, quarter %in% c(1,2)) |> group_by(quarter) |>
  summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv))
cat("\nexcluding 'Out Of State':\n")
print(ld |> filter(year==2026, quarter %in% c(1,2), county != "Out Of State") |>
  summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv))

cat("\n=== context: full-year shares from companion ===\n")
print(ld |> group_by(year) |> filter(year>=2021) |>
  summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv, .groups="drop"))

cat("\n=== van/commercial-ish models in local file, 2026 units ===\n")
print(cu |> filter(year==2026, grepl("Transit|Zevo|ProMaster|Sprinter|Commercial", model, ignore.case=TRUE)) |>
  group_by(make, model) |> summarise(units=sum(n), .groups="drop"))

# call 33: executeCode: Characterize Out Of State bucket effect on share
library(readxl); library(dplyr); options(width=120)
f <- "data/ldv.xlsx"
ld <- read_excel(f, sheet="Data", skip=1, col_names=c("year","quarter","county","zev","total_ldv","share"))
ld <- mutate(ld, county = trimws(county))
cat("=== 'Out Of State' bucket, by year ===\n")
print(ld |> filter(county=="Out Of State") |> group_by(year) |>
  summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv, .groups="drop") |> filter(year>=2020))
cat("\n=== statewide excluding Out Of State, by year ===\n")
print(ld |> filter(county!="Out Of State") |> group_by(year) |>
  summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv, .groups="drop") |> filter(year>=2020))
cat("\n=== 2026 Q1+Q2 detail: out-of-state rows ===\n")
print(ld |> filter(year==2026, quarter %in% c(1,2), county=="Out Of State"))
cat("\n=== largest counties 2026 Q1+Q2 by share ===\n")
print(ld |> filter(year==2026, quarter %in% c(1,2), county!="Out Of State") |>
  group_by(county) |> summarise(zev=sum(zev), ldv=sum(total_ldv), share=zev/ldv) |>
  slice_max(ldv, n=8) |> arrange(desc(share)))

# call 34: executeCode: Apples-to-apples reconciliation of the two files
library(readxl); library(dplyr); options(width=120)
f <- "data/ldv.xlsx"
ld <- read_excel(f, sheet="Data", skip=1, col_names=c("year","quarter","county","zev","total_ldv","share"))
ld <- mutate(ld, county = trimws(county))
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet="County", skip=1, col_names=c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, county = trimws(county))

# apples-to-apples: 2026 Q1+Q2 only, county level
a <- cu |> filter(year==2026, quarter %in% c(1,2)) |> group_by(county) |> summarise(local=sum(n), .groups="drop")
b <- ld |> filter(year==2026, quarter %in% c(1,2)) |> group_by(county) |> summarise(comp=sum(zev), .groups="drop")
j <- full_join(a,b,by="county") |> mutate(diff=local-comp)
cat("2026 Q1+Q2 county-level reconciliation: local total", sum(j$local), "companion total", sum(j$comp),
    " pct diff", round(100*(sum(j$local)-sum(j$comp))/sum(j$comp),2), "%\n")
print(j |> arrange(desc(abs(diff))) |> slice_head(n=6))

# confirm exact agreement for completed years (validates same pipeline, diff is only in 2026 preliminary)
for (y in 2022:2025) {
  L <- sum(cu$n[cu$year==y]); C <- sum(ld$zev[ld$year==y])
  cat(y, "local:", L, " companion:", C, " identical:", L==C, "\n")
}

# call 35: executeCode: Final verification of sparsity and heavy-duty exclusion  [last line errored]
library(readxl); library(dplyr); options(width=120)
p <- "data/New_ZEV_Sales_Last_updated_07-17-2026_ada.xlsx"
cu <- read_excel(p, sheet="County", skip=1, col_names=c("year","quarter","county","fuel_type","make","model","n"))
cu <- mutate(cu, county = trimws(county))

cat("min n:", min(cu$n), "-> zero-count rows present:", any(cu$n==0), "; grid density:",
    round(nrow(cu)/(59*72*3*52*262)*100, 6), "% of theoretical full cross-classification\n")
cat("BrightDrop (medium-duty van) by year:\n")
print(cu |> filter(grepl("BrightDrop|Zevo", paste(make,model), ignore.case=TRUE)) |>
  group_by(year) |> summarise(units=sum(n), .groups="drop"))
cat("BrightDrop units in 2026:", sum(cu$n[cu$year==2026 & grepl("BrightDrop|Zevo", paste(cu$make,cu$model), ignore.case=TRUE)]), "\n\n")

cat("2026 per-quarter totals (local file):\n")
print(cu |> filter(year==2026) |> group_by(quarter) |>
  summarise(across(c(Electric=`Electric`, PHEV, Hydrogen), ~0), .groups="drop"))
