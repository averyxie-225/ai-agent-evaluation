# Run from the repository root with Rscript project-4/prepare-data.R.
# Fetch only public election results. Existing inputs are left in place.
library(tidyverse)
library(readxl)
stopifnot(file.exists("project.qmd"),file.exists("run-3/agent-code.R"))
options(timeout=max(getOption("timeout"),180))
fetch <- function(url,dest) {
  if (file.exists(dest)) return(invisible(NULL))
  tmp <- tempfile()
  on.exit(unlink(tmp))
  stopifnot(download.file(url,tmp,mode="wb")==0,file.copy(tmp,dest,overwrite=FALSE))
}
dir.create("run-3/data",recursive=TRUE,showWarnings=FALSE)
precinct <- "state_g24_sov_data_by_g24_srprec.csv"
raw_path <- file.path("run-3/data",precinct)
if (!file.exists(raw_path)) {
  zipfile <- tempfile(fileext=".zip")
  fetch("https://statewidedatabase.org/pub/data/G24/state/state_g24_sov_data_by_g24_srprec.zip",zipfile)
  entries <- unzip(zipfile,list=TRUE)$Name
  target <- entries[basename(entries)==precinct]
  stopifnot(length(target)==1)
  unzip(zipfile,files=target,exdir="run-3/data",junkpaths=TRUE,overwrite=FALSE)
}
district <- "project-4/g24-results-by-district.xlsx"
fetch("https://elections.cdn.sos.ca.gov/sov/2024-general/sov/25-us-rep-congress.xlsx",district)
official <- read_excel(district,col_names=FALSE,col_types="text",.name_repair="unique_quiet")
stopifnot(ncol(official)==3,sum(trimws(official[[1]])=="District Totals",na.rm=TRUE)==52)
# Rebuild the comparison file using the filtering rules in the student's analysis.
sov <- read_csv(raw_path,show_col_types=FALSE)
my_clean <- sov |>
  filter(ASSAIP01 != "***", CDDIST %in% 1:52) |>
  mutate(across(ASSAIP01:USSREP01, as.numeric)) |>
  select(COUNTY,FIPS,SRPREC,SRPREC_KEY,CDDIST,TOTREG,TOTVOTE,
         CNGDEM01,CNGDEM02,CNGREP01,CNGREP02,CNGIND01)
if (!file.exists("project-4/g24-clean.csv")) write_csv(my_clean,"project-4/g24-clean.csv")
if (!file.exists("run-3/data/clean/ca2024_house_precinct_clean.csv")) {
  local({
    old <- setwd("run-3")
    on.exit(setwd(old))
    source("agent-code.R",local=TRUE)
  })
}
