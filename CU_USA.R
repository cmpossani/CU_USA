

library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(janitor)

read_ncua_txt <- function(path) {
  read_csv(path, show_col_types = FALSE, progress = FALSE) |> clean_names()
}

# --- arquivos
acct_path <- file.path(data_dir, "AcctDesc.txt")
acctdesc  <- read_ncua_txt(acct_path)

fs_files <- list.files(data_dir, pattern = "^FS220.*\\.txt$", full.names = TRUE, ignore.case = TRUE)

# --- tabela de apoio para busca por texto
acctdesc2 <- acctdesc %>%
  mutate(.text   = apply(across(everything(), as.character), 1, \(x) paste(na.omit(x), collapse = " | "))) %>%
  mutate(.text_l = str_to_lower(.text))

# --- candidatos (você já viu que Acct_010 é TOTAL ASSETS)
assets_rows <- acctdesc2 %>%
  filter(str_detect(.text_l, "total assets|assets, total|total of assets"))

income_rows <- acctdesc2 %>%
  filter(str_detect(.text_l, "net income|net earnings|income \\(loss\\)|earnings \\(loss\\)"))

# --- extrair códigos: aceita "Acct_010" e "ACCT_010"
extract_acct_codes <- function(text_vec) {
  # pega tokens tipo Acct_010, ACCT_388, Acct_661A etc
  codes <- str_extract_all(text_vec, "(?i)acct_[0-9]{3,4}[a-z0-9]*") |> unlist()
  codes <- unique(codes)
  # normaliza para minúsculo e formato de coluna do dataset (clean_names)
  janitor::make_clean_names(str_to_lower(codes))
}

assets_codes <- extract_acct_codes(assets_rows$.text)
income_codes <- extract_acct_codes(income_rows$.text)

cat("\nCódigos candidatos para TOTAL ASSETS:\n"); print(assets_codes)
cat("\nCódigos candidatos para NET INCOME:\n"); print(income_codes)

# --- localizar em quais arquivos FS220 cada código aparece
find_code_in_files <- function(code_vec, files) {
  if (length(code_vec) == 0) return(tibble(code = character(), files = character()))
  
  map(code_vec, \(code) {
    hits <- keep(files, \(f) {
      nms <- names(read_ncua_txt(f))
      code %in% nms
    })
    tibble(code = code, files = paste(basename(hits), collapse = ", "))
  }) |> bind_rows()
}

assets_where <- find_code_in_files(assets_codes, fs_files)
income_where <- find_code_in_files(income_codes, fs_files)

cat("\n=== Onde aparecem ASSETS ===\n"); print(assets_where)
cat("\n=== Onde aparecem INCOME ===\n"); print(income_where)

# --- escolher o primeiro que aparece (pode trocar manualmente depois)
pick_first_present <- function(where_tbl) {
  where_tbl %>%
    filter(files != "") %>%
    slice(1) %>%
    pull(code)
}

assets_col <- pick_first_present(assets_where)
income_col <- pick_first_present(income_where)

cat("\nEscolhido TOTAL ASSETS:", assets_col, "\n")
cat("Escolhido NET INCOME:", income_col, "\n")

if (length(assets_col) == 0 || length(income_col) == 0) {
  stop("Não consegui localizar automaticamente assets/income em FS220*. Confira assets_where e income_where.")
}

# --- carregar só o necessário
load_needed_cols <- function(files, cols_needed) {
  pieces <- list()
  
  for (f in files) {
    df <- read_ncua_txt(f)
    if (all(c("cu_number", "cycle_date") %in% names(df)) && any(cols_needed %in% names(df))) {
      pieces[[basename(f)]] <- df %>%
        select(any_of(c("cu_number", "cycle_date", cols_needed)))
    }
  }
  
  if (length(pieces) == 0) stop("Nenhum FS220 continha as colunas necessárias.")
  reduce(pieces, full_join, by = c("cu_number", "cycle_date"))
}

panel <- load_needed_cols(fs_files, c(assets_col, income_col))

# --- calcular ROA (por padrão, anualizado simples)
roa_panel <- panel %>%
  mutate(
    cycle_date = as.POSIXct(
      cycle_date,
      format = "%m/%d/%Y %H:%M:%S",
      tz = "UTC"
    ),
    cycle_date = as.Date(cycle_date),
    
    total_assets = as.numeric(.data[[assets_col]]),
    net_income   = as.numeric(.data[[income_col]]),
    
    roa_qtr = net_income / total_assets,
    roa_annualized = (net_income * 4) / total_assets
  ) %>%
  select(cu_number, cycle_date, total_assets, net_income, roa_qtr, roa_annualized) %>%
  filter(!is.na(roa_annualized))


print(dplyr::glimpse(roa_panel))
write_csv(roa_panel, file.path(data_dir, "roa_panel.csv"))
cat("\nGerado:", file.path(data_dir, "roa_panel.csv"), "\n")


assets_col
income_col

df <- read_ncua_txt(f)

# lista colunas ACCT
acct_cols <- names(df)[str_detect(names(df), "^acct_")]

# encontre ACCT com soma absoluta > 0 (indicando que tem valores)
nonzero <- map_dfr(acct_cols, \(cc) {
  x <- suppressWarnings(as.numeric(df[[cc]]))
  tibble(
    col = cc,
    sum_abs = sum(abs(x), na.rm = TRUE),
    n_nonzero = sum(x != 0, na.rm = TRUE)
  )
}) %>%
  arrange(desc(sum_abs))

head(nonzero, 30)

income_like <- nonzero %>%
  filter(str_detect(col, "acct_3|acct_4|acct_6")) %>%  # resultado costuma estar em séries específicas
  slice_head(n = 50)

income_like

acctdesc %>%
  filter(account %in% str_to_title(str_replace(income_like$col, "acct_", "Acct_"))) %>%
  select(account, acct_name, acct_desc, table_name, annualize) %>%
  slice_head(n = 30)

acctdesc %>%
  filter(fpr_account == TRUE) %>%
  filter(str_detect(str_to_lower(acct_name), "net income|net earnings")) %>%
  select(account, acct_name, table_name, annualize) %>%
  arrange(table_name, account)

assets_col
income_col
head(assets_where, 20)
head(income_where, 20)



assets_col <- "acct_010"
income_col <- "acct_602"

panel <- load_needed_cols(fs_files, c(assets_col, income_col))

roa_panel <- panel %>%
  mutate(
    cycle_date = as.POSIXct(cycle_date, format = "%m/%d/%Y %H:%M:%S", tz = "UTC"),
    cycle_date = as.Date(cycle_date),
    
    total_assets = as.numeric(.data[[assets_col]]),
    net_income   = as.numeric(.data[[income_col]]),
    
    roa_qtr = net_income / total_assets,
    roa_annualized = (net_income * 4) / total_assets
  ) %>%
  select(cu_number, cycle_date, total_assets, net_income, roa_qtr, roa_annualized) %>%
  filter(!is.na(roa_annualized))

summary(roa_panel$roa_annualized)
head(roa_panel)



library(dplyr)
library(stringr)

fs220_path <- fs_files[str_detect(basename(fs_files), "^FS220\\.txt$")][1]
fs220_path

df_fs220 <- read_ncua_txt(fs220_path)

# checar coluna existe
"acct_602" %in% names(df_fs220)

# checar estatísticas
summary(as.numeric(df_fs220$acct_602))
sum(as.numeric(df_fs220$acct_602) != 0, na.rm = TRUE)

# veja 10 linhas onde não é zero
df_fs220 %>%
  transmute(cu_number, cycle_date, acct_010 = as.numeric(acct_010), acct_602 = as.numeric(acct_602)) %>%
  filter(acct_602 != 0) %>%
  slice_head(n = 10)


summary(as.numeric(df_fs220$acct_388))
sum(as.numeric(df_fs220$acct_388) != 0, na.rm = TRUE)

df_fs220 %>%
  transmute(cu_number, cycle_date, acct_010 = as.numeric(acct_010), acct_388 = as.numeric(acct_388)) %>%
  filter(acct_388 != 0) %>%
  slice_head(n = 10)


summary(as.numeric(df_fs220$acct_388))
sum(as.numeric(df_fs220$acct_388) != 0, na.rm = TRUE)

df_fs220 %>%
  transmute(cu_number, cycle_date,
            total_assets = as.numeric(acct_010),
            net_income = as.numeric(acct_388)) %>%
  filter(net_income != 0) %>%
  slice_head(n = 10)


fs220 <- read_ncua_txt(fs_files[str_detect(basename(fs_files), "^FS220\\.txt$")][1])
fs220a <- read_ncua_txt(fs_files[str_detect(basename(fs_files), "^FS220A\\.txt$")][1])
summary(as.numeric(fs220a$acct_661a))
sum(as.numeric(fs220a$acct_661a) != 0, na.rm = TRUE)


roa_panel <- fs220 %>%
  select(cu_number, cycle_date, total_assets = acct_010) %>%
  left_join(
    fs220a %>%
      select(cu_number, cycle_date, net_income = acct_661a),
    by = c("cu_number", "cycle_date")
  ) %>%
  mutate(
    cycle_date = as.Date(as.POSIXct(cycle_date,
                                    format = "%m/%d/%Y %H:%M:%S",
                                    tz = "UTC")),
    total_assets = as.numeric(total_assets),
    net_income   = as.numeric(net_income),
    roa = net_income / total_assets
  ) %>%
  filter(!is.na(roa))

summary(roa_panel$roa)
head(roa_panel)


roa_panel <- roa_panel %>%
  mutate(roa_pct = 100 * roa)

summary(roa_panel$roa_pct)

roa_panel %>%
  arrange(desc(roa)) %>%
  slice_head(n = 20)


roa_panel <- roa_panel %>%
  arrange(cu_number, cycle_date) %>%
  group_by(cu_number) %>%
  mutate(avg_assets = (total_assets + lag(total_assets)) / 2,
         roa_avg_assets = net_income / avg_assets) %>%
  ungroup()

readr::write_csv(roa_panel, file.path(data_dir, "roa_2024q4_panel.csv"))


library(ggplot2)

library(ggplot2)

ggplot(roa_panel, aes(x = "All Credit Unions", y = roa)) +
  geom_boxplot(
    fill = "gray85",
    color = "gray30",
    outlier.shape = NA,
    width = 0.4
  ) +
  geom_jitter(
    width = 0.15,
    alpha = 0.3,
    size = 1
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  labs(
    title = "Heterogeneity of ROA across U.S. Credit Unions",
    x = NULL,
    y = "Return on Assets (ROA)"
  ) +
  theme_minimal(base_size = 13)


ggplot(roa_panel, aes(x = "", y = roa)) +
  geom_boxplot(fill = "gray80", color = "black") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  labs(
    title = "Distribution of ROA across U.S. Credit Unions",
    x = NULL,
    y = "Return on Assets (ROA)"
  ) +
  theme_minimal(base_size = 13)


library(ggplot2)

n_cu <- dplyr::n_distinct(roa_panel$cu_number)
periodo <- format(min(roa_panel$cycle_date), "%d %b %Y")

ggplot(roa_panel, aes(x = "All Credit Unions", y = roa)) +
  geom_boxplot(
    fill = "gray85",
    color = "gray30",
    outlier.shape = NA,
    width = 0.4
  ) +
  geom_jitter(
    width = 0.15,
    alpha = 0.3,
    size = 1
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
  labs(
    title = "Heterogeneity of ROA across U.S. Credit Unions",
    subtitle = paste0(
      "Period: ", periodo,
      " | Number of credit unions (N) = ", n_cu
    ),
    x = NULL,
    y = "Return on Assets (ROA)",
    caption = "Source: NCUA Call Reports (FS220 and FS220A)"
  ) +
  theme_minimal(base_size = 13)


###

library(ggplot2)

n_cu <- dplyr::n_distinct(roa_panel$cu_number)
periodo <- format(min(roa_panel$cycle_date), "%d %b %Y")

ggplot(roa_panel, aes(x = "All Credit Unions", y = roa)) +
  geom_boxplot(
    fill = "gray85",
    color = "gray30",
    outlier.shape = NA,
    width = 0.4
  ) +
  geom_jitter(
    width = 0.15,
    alpha = 0.3,
    size = 1
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 0.1)
  ) +
  coord_cartesian(ylim = c(-0.10, 0.20)) +
  labs(
    title = "Heterogeneity of ROA across U.S. Credit Unions",
    subtitle = paste0(
      "Period: ", periodo,
      " | Number of credit unions (N) = ", n_cu
    ),
    x = NULL,
    y = "Return on Assets (ROA)",
    caption = "Source: NCUA Call Reports (FS220 and FS220A)"
  ) +
  theme_minimal(base_size = 13)


roa_panel %>%
  summarise(
    mean = mean(roa, na.rm = TRUE),
    sd = sd(roa, na.rm = TRUE),
    cv = sd / abs(mean),
    p10 = quantile(roa, 0.10, na.rm = TRUE),
    p90 = quantile(roa, 0.90, na.rm = TRUE)
  )


library(dplyr)
library(scales)
library(tidyr)


roa_decis <- roa_panel %>%
  summarise(
    P10 = quantile(roa, 0.10, na.rm = TRUE),
    P20 = quantile(roa, 0.20, na.rm = TRUE),
    P30 = quantile(roa, 0.30, na.rm = TRUE),
    P40 = quantile(roa, 0.40, na.rm = TRUE),
    P50 = quantile(roa, 0.50, na.rm = TRUE),
    P60 = quantile(roa, 0.60, na.rm = TRUE),
    P70 = quantile(roa, 0.70, na.rm = TRUE),
    P80 = quantile(roa, 0.80, na.rm = TRUE),
    P90 = quantile(roa, 0.90, na.rm = TRUE)
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Decile",
    values_to = "ROA"
  ) %>%
  mutate(
    ROA_pct = percent(ROA, accuracy = 0.01)
  )

roa_decis


library(knitr)
library(kableExtra)

roa_decis %>%
  select(Decile, ROA_pct) %>%
  kable(
    col.names = c("Decile", "ROA (%)"),
    caption = "Decile Distribution of ROA across U.S. Credit Unions (Dec 31, 2024)",
    align = c("c", "c")
  ) %>%
  kable_styling(full_width = FALSE)

