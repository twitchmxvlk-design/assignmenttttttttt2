# -------------------------------
# 0) Install & load packages
# -------------------------------
install.packages(c("devtools", "dplyr", "lubridate", "readr"))
devtools::install_github("tomz23/OpenSourceAP.DownloadR")

library(OpenSourceAP.DownloadR)
library(dplyr)
library(lubridate)
library(readr)

# -------------------------------------------------------------------------------------
# 1) Download Accruals anomaly from OSAP: Download the zero-cost long–short returns
# Read teh column " Acronym" in Table 2 in Chen adn Zimmermann (2022)
# The publically available version of the paper: https://papers.ssrn.com/sol3/papers.cfm?abstract_id=3604626
# ------------------------------------------------------------------------------------
openap <- OpenAP$new()

acc_returns <- openap$dl_port(
                               type = "op",           # original long-short portfolio
                               acronyms = "Accruals") # set your own acronums here!

acc_ls <- acc_returns %>% 
          filter(Nlong > 0, Nshort > 0)

# Inspect
head(acc_ls)

# -------------------------------
# 2) Download and clean Fama-French 5 factors
# -------------------------------
ff5_zip <- tempfile()
ff5_url <- "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/F-F_Research_Data_5_Factors_2x3_CSV.zip"
download.file(ff5_url, ff5_zip, mode = "wb")

# Unzip
ff5_file <- unzip(ff5_zip, list = TRUE)$Name[1]
unzipped_file <- unzip(ff5_zip, files = ff5_file, exdir = tempdir())

# Read CSV
ff5_raw <- read_csv(unzipped_file, skip = 3, show_col_types = FALSE)

# Clean data: remove footer rows
ff5_clean <- ff5_raw %>% filter(!is.na(`Mkt-RF`))

# Convert columns and create date
ff5 <- ff5_clean %>%
  mutate(
    date = as.Date(paste0(substr(...1, 1, 4), "-", substr(...1, 5, 6), "-01")),
    Mkt.RF = as.numeric(`Mkt-RF`) / 100,
    SMB = as.numeric(SMB) / 100,
    HML = as.numeric(HML) / 100,
    RMW = as.numeric(RMW) / 100,
    CMA = as.numeric(CMA) / 100,
    RF = as.numeric(RF) / 100
  ) %>%
  select(date, Mkt.RF, SMB, HML, RMW, CMA, RF)

head(ff5)

# -------------------------------
# 3) Merge Accruals with FF5 factors
# -------------------------------
acc_ls <- acc_ls %>% mutate(yearmonth = format(date, "%Y-%m"))

ff5 <- ff5 %>% mutate(yearmonth = format(date, "%Y-%m"))

merged_data <- acc_ls %>% inner_join(ff5, by = "yearmonth") %>%
               mutate(Accruals_excess = ret - RF)

head(merged_data)

# -------------------------------
# 4) Run Fama-French 5-factor regression
# -------------------------------
ff5_model <- lm(Accruals_excess ~ Mkt.RF + SMB + HML + RMW + CMA, data = merged_data)
summary(ff5_model)

 

