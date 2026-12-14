#01_get_data.R : e-Stat などからデータを取得する

library(estatapi)
library(dplyr)

appid <- Sys.getenv("ESTAT_APPID")

lfs_list <- estat_getStatsList(
  appId = appid,
  searchWord = "労働力調査　AND 都道府県"
)

nrow(lfs_list)
names(lfs_list)

lfs_list |>
  select(`@id`,STATISTICS_NAME,TITLE,CYCLE,SURVEY_DATE) |>
  View()

library(stringr)

lfs_pref <- lfs_list |>
  filter(str_detect(TITLE, "都道府県"))

nrow(lfs_pref)


lfs_list2 <- estat_getStatsList(
  appId = appid,
  searchWord = "モデル推計"
)

nrow(lfs_list2)

#労働力調査　都道府県別結果（モデル推計値）年平均ーーーーーー
url_lfs <- "https://www.e-stat.go.jp/stat-search/file-download?statInfId=000031952605&fileKind=0"

download.file(
  url = url_lfs,
  destfile = "data/raw/lfs_pref_model.xlsx",
  mode = "wb")

library(readxl)

excel_sheets("data/raw/lfs_pref_model.xlsx")

lfs_raw <- read_excel(
  "data/raw/lfs_pref_model.xlsx",
  sheet = 1,
  col_names = FALSE
)

View(lfs_raw)

library(purrr)

path_lfs <- "data/raw/lfs_pref_model.xlsx"
sheets <- excel_sheets(path_lfs)

map(
  sheets[-1],
  \(s) read_excel(path_lfs, sheet = s, n_max=10, col_names = FALSE)
)

read_excel(path_lfs, sheet = 2, n_max = 10, col_names = FALSE) |>
  View()

map(
  sheets[-1],
  \(s) read_excel(path_lfs, sheet = s, range = "C4", col_names = FALSE)
)
map_chr(
  sheets[-1],
  \(s) read_excel(path_lfs, sheet = s, n_max = 10, col_names = FALSE,
                  .name_repair = "unique_quiet")[[3]][4]
)

emp_raw <- read_excel(
  path_lfs,
  sheet = 4,
  col_names = FALSE,
  .name_repair = "unique_quiet"
)

dim(emp_raw)
tail(emp_raw[, 1:4], 10) f

pref_names <- emp_raw |>
  filter(...2 == "北海道")　|>
  select(-1) |>
  unlist()

names(emp_raw) <- c("year", pref_names)

emp_wide <- emp_raw |>
  filter(str_detect(year, "^\\d{4}$"))

dim(emp_wide)
emp_wide[,1:5]

library(tidyr)
library(readr)

emp_long <- emp_wide |>
  pivot_longer(
    cols = -year,
    names_to = "pref",
    values_to = "employed"
  )|>
  mutate(
    year = as.integer(year),
    employed = parse_number(employed)
  )

nrow(emp_long)
sum(is.na(emp_long$employed))

emp_long |>
  filter(year == 2011, pref%in% c("岩手県","宮城県","福島県"))

read_lfs_sheet <- function(sheet_no, value_name){
  raw <- read_excel(
    path_lfs,
    sheet = sheet_no,
    col_names = FALSE,
    .name_repair = "unique_quiet"
  )
  pref_names <- raw|>
    filter(...2 == "北海道") |>
    select(-1) |>
    unlist()

  names(raw) <- c("year",pref_names)

  out <- raw |>
    filter(str_detect(year,"^\\d{4}$")) |>
    pivot_longer(cols = -year, names_to = "pref",values_to = "value") |>
    mutate(
      year = as.integer(year),
      value = parse_number(value)
    )
    names(out)[3] <- value_name
    out
}

emp <- read_lfs_sheet(4, "employed")
identical(emp, emp_long)

pop <- read_lfs_sheet(2, "pop15")
unemp <- read_lfs_sheet(7, "unemp_rate")

nrow(pop)
nrow(unemp)
sum(is.na(pop$pop15))
sum(is.na(unemp$unemp_rate))

setdiff(unique(unemp$pref), unique(pop$pref))

unemp <- unemp |>
  filter(pref != "全国")

nrow(unemp)


lfs <- emp |>
  left_join(pop, by = c("year","pref")) |>
  left_join(unemp, by = c("year","pref")) |>
  mutate(emp_rate = employed / pop15*100)

nrow(lfs)
summary(lfs$emp_rate)

saveRDS(lfs, "data/lfs_pref.rds")

#地域別最低賃金（厚生労働省）ーーーーーーー
url_mw <- "https://www.mhlw.go.jp/content/11200000/001756130.xlsx"
path_mw <- "data/raw/minwage.xlsx"

download.file(url = url_mw, destfile = path_mw, mode = "wb")

excel_sheets(path_mw)

read_excel(path_mw, sheet = "H14~R8", n_max = 15,
           col_names = FALSE, .name_repair = "unique_quiet") |>
  View()

read_excel(path_mw, sheet = 1, n_max = 15,
           col_names = FALSE, .name_repair = "unique_quiet") |>
  View()

mw_raw <- read_excel(path_mw, sheet = 1,
                     col_names = FALSE, .name_repair = "unique_quiet")
mw_raw[1, c(2, 50)]

tail(mw_raw[, 1:3], 8)

names(mw_raw) <- c(
  "pref",
  paste0(rep(c("amount", "date"), times = 25), "_", rep(2002:2026, each = 2))
)

mw_wide <- mw_raw |>
  filter(
    str_detect(amount_2002,"^\\d+$"),
    !str_detect(pref,"全国")
  )

nrow(mw_wide)
head(mw_wide[, 1:5],3)

mw <- mw_wide |>
  pivot_longer(
    cols = -pref,
    names_to = c(".value","fy"),
    names_sep = "_"
  ) |>
  mutate(
    fy = as.integer(fy),
    amount = parse_number(amount),
    date = as.Date("1899-12-30") + as.numeric(date),
    pref = str_remove_all(pref, "\\s")
  )

nrow(mw)
sum(is.na(mw$amount))
sum(is.na(mw$date))
range(mw$date, na.rm = TRUE)
unique(mw$pref)

range(mw$date)
mw |> filter(pref == "北海道")　|> head(3)

lfs <- readRDS("data/lfs_pref.rds") |>
  mutate(pref_key = str_remove(pref, "[都府県]$"))

setdiff(unique(lfs$pref_key),unique(mw$pref))
setdiff(unique(mw$pref),unique(lfs$pref_key))

months <- expand_grid(
  pref = unique(mw$pref),
  month = seq(as.Date("2002-01-01"), as.Date("2025-12-01"),by = "month")
)

nrow(months)
head(months, 3)

mw_month <- months |>
  left_join(mw, join_by(pref, closest(month >= date)))

sum(is.na(mw_month$amount))

mw_month |>
  filter(pref == "東京",month >= as.Date("2025-08-01")) |>
  select(pref, month, fy,amount, date)

mw_cy <- mw_month |>
  mutate(year = as.integer(format(month, "%Y"))) |>
  group_by(pref, year) |>
  summarise(
    min_wage = mean(amount),
    n_na = sum(is.na(amount)),
    .groups = "drop"
  ) |>
  filter(n_na == 0) |>
  select(-n, na)
