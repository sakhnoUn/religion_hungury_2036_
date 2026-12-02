# ==============================================================================
# Соціологія релігії: Believing, Belonging & Practice в Угорщині (WVS 1981–2009)
# Аналіз за когортами народження (Birth Cohort) та хвилями (Wave)
# ==============================================================================

# 1. Встановлення (за потреби) та підключення бібліотек ------------------------
packages <- c("tidyverse", "scales", "patchwork", "knitr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(scales)
library(patchwork)
library(knitr)

# 2. Завантаження даних WVS Time Series 1981-2022 ------------------------------
wvs_raw <- read_csv(
  "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv",
  col_select = any_of(c("S002VS", "S003", "S017", "S020", "X002", "X003",
                        "F063", "F034", "F025", "A098", "F028"))
)
path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"

# Перевіряємо, чи існує файл і скільки важить (у байтах)
file.exists(path_csv)
file.info(path_csv)$size

# Читаємо перші 5 рядків як звичайний текст (без припущень про формат)
readLines(path_csv, n = 5, warn = FALSE)

# 1. Встановлення (за потреби) та підключення бібліотек ------------------------
packages <- c("tidyverse", "data.table", "scales", "patchwork", "knitr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(data.table)
library(scales)
library(patchwork)
library(knitr)

# 2. Швидке читання файлу (~1 ГБ) через data.table::fread() ----------------
path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"

# Спочатку дізнаємося точні назви колонок у файлі
hdr <- names(fread(path_csv, nrows = 0))

needed_vars <- c("S002VS", "S003", "S017", "S020", "X002", "X003",
                 "F063", "F034", "F025", "A098", "F028")
cols_to_read <- intersect(needed_vars, hdr)

# Читаємо лише потрібні колонки (прибираємо зайві лапки в рядках через quote = '"')
wvs_sub <- fread(
  path_csv,
  select = cols_to_read,
  quote = '"',
  showProgress = TRUE
)

# Прибираємо можливі подвійні лапки навколо значень (наприклад, ""EGY"" -> EGY)
wvs_sub[, (cols_to_read) := lapply(.SD, function(col) {
  if (is.character(col)) gsub('^"+|"+$', "", col) else col
}), .SDcols = cols_to_read]

# Перевіряємо, які колонки знайдено
print(cols_to_read)


path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"

# Читаємо перші 20 рядків як текст
first_lines <- readLines(path_csv, n = 20, warn = FALSE)

# Шукаємо рядок, у якому є згадка про S003, B_COUNTRY або F063
header_row <- grep("S003|B_COUNTRY|F063|F028", first_lines, ignore.case = TRUE)[1]
cat("Номер рядка із заголовками:", header_row, "\n")

# Показуємо перші 25 полів з цього рядка
if (!is.na(header_row)) {
  hdr_vec <- unlist(strsplit(gsub('"+', '', first_lines[header_row]), ","))
  print(hdr_vec[1:min(25, length(hdr_vec))])
}
path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"
sample_dt <- data.table::fread(path_csv, nrows = 5, quote = '"')
str(sample_dt[, 1:15])

# Перевіряємо перші 15 колонок у перших 1000 рядках на наявність 348 або "HUN"
big_sample <- data.table::fread(path_csv, nrows = 1000, quote = '"')
sapply(big_sample[, 1:15], function(x) any(grepl("348|HUN", as.character(x), ignore.case = TRUE)))

library(data.table)

path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"

# Читаємо весь файл без заголовків (колонки будуть V1, V2, ...)
# Якщо не вистачає RAM, спочатку подивимось скільки всього колонок:
n_cols <- ncol(fread(path_csv, nrows = 1, quote = '"'))
cat("Загальна кількість колонок у файлі:", n_cols, "\n")

# Шукаємо у перших 50 000 рядках колонки, де є 348 або HUN
sub_check <- fread(path_csv, nrows = 50000, quote = '"')
hit_cols <- names(sub_check)[sapply(sub_check, function(x) {
  any(grepl("(^|[^0-9])348([^0-9]|$)|HUN", as.character(x), ignore.case = TRUE))
})]
cat("Колонки з 348/HUN у перших 50k рядках:", paste(hit_cols, collapse = ", "), "\n")

library(data.table)

path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"

# Читаємо лише перші 20 колонок (вони найшвидше читаються і містять службові поля)
dt_head20 <- fread(path_csv, select = paste0("V", 1:20), quote = '"', showProgress = TRUE)

# Прибираємо зайві лапки з текстових колонок
dt_head20[, (names(dt_head20)) := lapply(.SD, function(x) {
  if (is.character(x)) gsub('^"+|"+$', "", x) else x
})]

# Шукаємо, в якій колонці серед V1:V20 є код країни 348
country_col <- names(dt_head20)[sapply(dt_head20, function(x) {
  suppressWarnings(any(as.numeric(x) == 348, na.rm = TRUE))
})]
cat("Колонка з кодом країни 348:", paste(country_col, collapse = ", "), "\n")

# Скільки рядків мають 348 у цій колонці
if (length(country_col) > 0) {
  cc <- country_col[1]
  hun_idx <- which(suppressWarnings(as.numeric(dt_head20[[cc]])) == 348)
  cat("Кількість респондентів Угорщини (348):", length(hun_idx), "\n")
  print(dt_head20[head(hun_idx, 5)])
}

# ==============================================================================
# Соціологія релігії: Believing, Belonging & Practice в Угорщині (WVS)
# Автоматичне визначення колонок у файлі V1..V1045 + аналіз за когортами й хвилями
# ==============================================================================

packages <- c("tidyverse", "data.table", "scales", "patchwork", "knitr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(data.table)
library(scales)
library(patchwork)
library(knitr)

path_csv <- "C:/Users/user/Desktop/sociology/religion/WVS_Time_Series_1981-2022_csv_v5_0.csv"
out_dir  <- "C:/Users/user/Desktop/sociology/religion/output_hungary"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 1. Фільтрація лише рядків Угорщини (V4 == 348) ----------------------------
# Читаємо файл через data.table::fread() і відразу беремо лише рядки Угорщини
dt_all <- fread(path_csv, quote = '"', showProgress = TRUE)

# Прибираємо зайві лапки з текстових полів
char_cols <- names(dt_all)[sapply(dt_all, is.character)]
if (length(char_cols) > 0) {
  dt_all[, (char_cols) := lapply(.SD, function(x) gsub('^"+|"+$', "", x)), .SDcols = char_cols]
}

# Фільтруємо Угорщину (ISO 3166-1 numeric = 348 у V4)
hun_raw <- dt_all[suppressWarnings(as.numeric(V4)) == 348]
cat("Кількість рядків Угорщини у датасеті:", nrow(hun_raw), "\n")

# Зберігаємо підмножину Угорщини для швидкого повторного запуску
saveRDS(hun_raw, file.path(out_dir, "hungary_raw_v1_v1045.rds"))
rm(dt_all); gc()

# 2. Допоміжні функції для пошуку потрібних колонок серед V1..V1045 ----------
to_num_clean <- function(x) {
  val <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(is.na(val) | val < 0, NA_real_, val)
}

# Перевіряємо хвилю у V3 (з твого попереднього виводу там було значення 1 і 5)
print(table(to_num_clean(hun_raw$V3), useNA = "ifany"))

# Автоматичний підбір колонок-кандидатів за типовими шкалами WVS
find_candidates <- function(dt) {
  res <- list()
  for (nm in names(dt)) {
    v <- to_num_clean(dt[[nm]])
    non_na <- v[!is.na(v)]
    if (length(non_na) < 200) next
    u <- sort(unique(non_na))
    
    # Шкала 1..10 (наприклад, F063: How important is God in your life)
    if (min(u) >= 1 && max(u) <= 10 && length(u) >= 7) {
      res$scale_1_10 <- c(res$scale_1_10, nm)
    }
    # Відвідування служб (F028: зазвичай коди 1..7 або 1..8)
    if (min(u) >= 1 && max(u) <= 8 && length(u) >= 5 && length(u) <= 8) {
      res$scale_1_7_8 <- c(res$scale_1_7_8, nm)
    }
    # Релігійна людина (F034: зазвичай 1, 2, 3)
    if (all(u %in% 1:3) && length(u) >= 2) {
      res$scale_1_3 <- c(res$scale_1_3, nm)
    }
    # Рік народження або рік опитування (4-значні числа 1890..2015)
    if (median(non_na) > 1890 && median(non_na) < 2015 && max(non_na) - min(non_na) >= 20) {
      res$year_like <- c(res$year_like, nm)
    }
    # Вік (15..99)
    if (min(u) >= 14 && max(u) <= 105 && length(u) > 30) {
      res$age_like <- c(res$age_like, nm)
    }
    # Вага вибірки (додатні дробові або нормовані числа)
    if (any(non_na %% 1 != 0) && min(non_na) > 0 && max(non_na) < 20) {
      res$weight_like <- c(res$weight_like, nm)
    }
  }
  res
}

cand <- find_candidates(hun_raw)
print(cand)

# Виводимо перші 10 значень для кожної групи кандидатів, щоб можна було точно звірити
for (grp in names(cand)) {
  cat("\n--- Кандидати для:", grp, "---\n")
  print(head(hun_raw[, cand[[grp]], with = FALSE], 10))
}

library(data.table)

out_dir <- "C:/Users/user/Desktop/sociology/religion/output_hungary"
hun_raw <- readRDS(file.path(out_dir, "hungary_raw_v1_v1045.rds"))

clean_num <- function(x) {
  v <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(is.na(v) | v < 0, NA_real_, v)
}

# 1. Перевіряємо демографію та ваги (колонки 19..30 та 955..970)
demo_cols <- c(paste0("V", 20:26), paste0("V", 958:965))
demo_cols <- intersect(demo_cols, names(hun_raw))
print(summary(as.data.frame(lapply(hun_raw[, ..demo_cols], clean_num))))

# 2. Перевіряємо колонки в районі F-змінних (V640..V710) та A098 (V80..V100)
rel_scan_cols <- c(paste0("V", 80:100), paste0("V", 650:705))
rel_scan_cols <- intersect(rel_scan_cols, names(hun_raw))

# Показуємо колонки, де є непорожні валідні значення у респондентів Угорщини
valid_rel_cols <- rel_scan_cols[sapply(hun_raw[, ..rel_scan_cols], function(x) {
  sum(!is.na(clean_num(x))) > 500
})]
cat("Колонки з >500 валідними значеннями у блоках A/F:\n")
print(valid_rel_cols)


library(data.table)

out_dir <- "C:/Users/user/Desktop/sociology/religion/output_hungary"
hun_raw <- readRDS(file.path(out_dir, "hungary_raw_v1_v1045.rds"))

clean_num <- function(x) {
  v <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(is.na(v) | v < 0, NA_real_, v)
}

rel_cols <- c("V671", "V680", "V682", "V683", "V685", "V687", "V691", "V692", "V693", "V694", "V695")
for (col in rel_cols) {
  cat("\n=== Колонка:", col, "===\n")
  print(table(clean_num(hun_raw[[col]]), useNA = "ifany"))
}




# ==============================================================================
# ФІНАЛЬНИЙ СКРИПТ: Believing, Belonging & Practice в Угорщині (WVS)
# Розрахунок за когортами народження (Birth Cohort) та хвилями (Wave)
# ==============================================================================

packages <- c("tidyverse", "data.table", "scales", "patchwork", "knitr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(data.table)
library(scales)
library(patchwork)
library(knitr)

out_dir <- "C:/Users/user/Desktop/sociology/religion/output_hungary"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

hun_raw <- readRDS(file.path(out_dir, "hungary_raw_v1_v1045.rds"))

clean_num <- function(x) {
  v <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(is.na(v) | v < 0, NA_real_, v)
}

w_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (sum(ok) == 0) return(NA_real_)
  weighted.mean(x[ok], w[ok])
}

# 1. Підготовка даних та індикаторів ------------------------------------------
hun <- as_tibble(hun_raw) %>%
  mutate(
    wave_num   = clean_num(V3),
    survey_yr  = clean_num(V23),
    weight     = clean_num(V21),
    weight     = if_else(is.na(weight) | weight <= 0, 1, weight),
    
    birth_year = clean_num(V959),
    age        = clean_num(V961),
    birth_year = if_else(is.na(birth_year) & !is.na(survey_yr) & !is.na(age),
                         survey_yr - age, birth_year),
    
    wave_label = factor(
      wave_num,
      levels = c(1, 3, 5),
      labels = c("WVS 1\n(1981–1984)", "WVS 3\n(1994–1998)", "WVS 5\n(2005–2009)")
    ),
    
    cohort = case_when(
      birth_year < 1930                       ~ "<1930",
      birth_year >= 1930 & birth_year <= 1939 ~ "1930–1939",
      birth_year >= 1940 & birth_year <= 1949 ~ "1940–1949",
      birth_year >= 1950 & birth_year <= 1959 ~ "1950–1959",
      birth_year >= 1960 & birth_year <= 1969 ~ "1960–1969",
      birth_year >= 1970 & birth_year <= 1979 ~ "1970–1979",
      birth_year >= 1980                      ~ "1980+",
      TRUE ~ NA_character_
    ),
    cohort = factor(cohort, levels = c(
      "<1930", "1930–1939", "1940–1949", "1950–1959",
      "1960–1969", "1970–1979", "1980+"
    )),
    
    rel_person = clean_num(V691),  # самоідентифікація як релігійної людини (1 = релігійна людина)
    denom_val  = clean_num(V682),  # конфесійна приналежність (0 = немає конфесії, >0 = належить)
    attend_val = clean_num(V685),  # частота відвідування богослужінь (1..8)
    
    # Основні бінарні показники (0 або 1 -> зважене середнє дає частку у вибірці)
    believing = if_else(!is.na(rel_person), as.numeric(rel_person == 1), NA_real_),
    belonging = if_else(!is.na(denom_val),  as.numeric(denom_val > 0),   NA_real_),
    practice  = if_else(!is.na(attend_val), as.numeric(attend_val %in% 1:3), NA_real_)
  ) %>%
  filter(!is.na(wave_label))

cat("=== Перевірка вибірки Угорщини по хвилях ===\n")
print(count(hun, wave_label))

# 2. Таблиці розрахунків -----------------------------------------------------
by_wave <- hun %>%
  group_by(wave_label) %>%
  summarise(
    n         = n(),
    Believing = w_mean(believing, weight),
    Belonging = w_mean(belonging, weight),
    Practice  = w_mean(practice, weight),
    .groups   = "drop"
  )

by_cohort <- hun %>%
  filter(!is.na(cohort)) %>%
  group_by(cohort) %>%
  summarise(
    n         = n(),
    Believing = w_mean(believing, weight),
    Belonging = w_mean(belonging, weight),
    Practice  = w_mean(practice, weight),
    .groups   = "drop"
  )

by_cohort_wave <- hun %>%
  filter(!is.na(cohort)) %>%
  group_by(wave_label, cohort) %>%
  summarise(
    n         = n(),
    Believing = w_mean(believing, weight),
    Belonging = w_mean(belonging, weight),
    Practice  = w_mean(practice, weight),
    .groups   = "drop"
  ) %>%
  filter(n >= 20)

cat("\n=== 1. За хвилями (By Wave) ===\n")
print(kable(by_wave %>% mutate(across(Believing:Practice, ~ percent(.x, accuracy = 0.1)))))

cat("\n=== 2. За когортами народження (By Birth Cohort) ===\n")
print(kable(by_cohort %>% mutate(across(Believing:Practice, ~ percent(.x, accuracy = 0.1)))))

cat("\n=== 3. За когортами × хвилями (Cohort × Wave) ===\n")
print(kable(by_cohort_wave %>% mutate(across(Believing:Practice, ~ percent(.x, accuracy = 0.1)))))

# Підготовка даних у довгому форматі для графіків
wave_long <- by_wave %>%
  pivot_longer(c(Believing, Belonging, Practice), names_to = "Dimension", values_to = "Share") %>%
  mutate(Dimension = factor(Dimension, levels = c("Believing", "Belonging", "Practice")))

cohort_long <- by_cohort %>%
  pivot_longer(c(Believing, Belonging, Practice), names_to = "Dimension", values_to = "Share") %>%
  mutate(Dimension = factor(Dimension, levels = c("Believing", "Belonging", "Practice")))

cw_long <- by_cohort_wave %>%
  pivot_longer(c(Believing, Belonging, Practice), names_to = "Dimension", values_to = "Share") %>%
  mutate(Dimension = factor(Dimension, levels = c("Believing", "Belonging", "Practice")))

# 3. Візуалізації (ggplot2) ----------------------------------------------------
theme_socio <- theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(color = "gray35", size = 11),
    legend.position  = "bottom",
    panel.grid.minor = element_blank(),
    strip.text       = element_text(face = "bold", size = 11)
  )

dim_colors <- c(
  "Believing" = "#2B5C8F",
  "Belonging" = "#D95F02",
  "Practice"  = "#1B9E77"
)

p1 <- ggplot(wave_long, aes(x = wave_label, y = Share, color = Dimension, group = Dimension)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.5) +
  geom_text(aes(label = percent(Share, accuracy = 1)), vjust = -1, size = 3.5, show.legend = FALSE) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_color_manual(values = dim_colors) +
  labs(
    title    = "Динаміка релігійності в Угорщині за хвилями WVS",
    subtitle = "Believing, Belonging та Practice (зважені частки, V21)",
    x        = "Хвиля WVS",
    y        = "Частка респондентів (%)",
    color    = "Вимір:"
  ) +
  theme_socio

p2 <- ggplot(cohort_long, aes(x = cohort, y = Share, color = Dimension, group = Dimension)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_color_manual(values = dim_colors) +
  labs(
    title    = "Релігійність за когортами народження в Угорщині",
    subtitle = "Поколіннєвий градієнт за об'єднаними хвилями WVS 1, 3 та 5",
    x        = "Когорта народження",
    y        = "Частка респондентів (%)",
    color    = "Вимір:"
  ) +
  theme_socio +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

p3 <- ggplot(cw_long, aes(x = wave_label, y = Share, color = cohort, group = cohort)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~ Dimension, ncol = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_color_viridis_d(option = "plasma", end = 0.9) +
  labs(
    title    = "Динаміка когорт у часі (Birth Cohort × Wave)",
    subtitle = "Відстеження кожної когорти народження по хвилях WVS (n ≥ 20)",
    x        = "Хвиля WVS",
    y        = "Частка респондентів (%)",
    color    = "Когорта:"
  ) +
  theme_socio +
  theme(axis.text.x = element_text(size = 9))

p4 <- ggplot(cw_long, aes(x = wave_label, y = fct_rev(cohort), fill = Share)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = percent(Share, accuracy = 1)), color = "white", fontface = "bold", size = 3.2) +
  facet_wrap(~ Dimension, ncol = 3) +
  scale_fill_viridis_c(option = "mako", direction = -1, limits = c(0, 1),
                       labels = percent_format(accuracy = 1)) +
  labs(
    title    = "Теплова карта: Believing, Belonging і Practice (Cohort × Wave)",
    subtitle = "Угорщина, WVS 1 (1981–1984), WVS 3 (1994–1998), WVS 5 (2005–2009)",
    x        = "Хвиля WVS",
    y        = "Когорта народження",
    fill     = "Частка (%)"
  ) +
  theme_socio

print(p1); print(p2); print(p3); print(p4)

# 4. Експорт результатів -------------------------------------------------------
write_csv(by_wave, file.path(out_dir, "hungary_by_wave.csv"))
write_csv(by_cohort, file.path(out_dir, "hungary_by_cohort.csv"))
write_csv(by_cohort_wave, file.path(out_dir, "hungary_by_cohort_wave.csv"))

ggsave(file.path(out_dir, "01_by_wave.png"), p1, width = 8, height = 5, dpi = 300)
ggsave(file.path(out_dir, "02_by_cohort.png"), p2, width = 8, height = 5, dpi = 300)
ggsave(file.path(out_dir, "03_cohort_x_wave_lines.png"), p3, width = 12, height = 5, dpi = 300)
ggsave(file.path(out_dir, "04_cohort_x_wave_heatmap.png"), p4, width = 12, height = 5.5, dpi = 300)




# ==============================================================================
# РОЗДІЛ 5. ПРОГНОЗ ДО 2036 РОКУ (З ДІАПАЗОНОМ) ТА BACK-CAST (САМОПЕРЕВІРКА)
# Запускати після основного скрипту, де визначено `hun` та `out_dir`
# ==============================================================================

# Допоміжні функції для безпечного логіт-перетворення часток (0..1)
to_logit <- function(p) {
  p_clip <- pmin(pmax(p, 0.01), 0.99)
  qlogis(p_clip)
}

from_logit <- function(z) {
  plogis(z)
}

# Підготовка когортно-хвильової бази для моделювання
# Використовуємо середній рік когорти (cohort_mid) та рік опитування (survey_yr)
model_df <- hun %>%
  filter(!is.na(cohort), !is.na(survey_yr), !is.na(weight)) %>%
  mutate(
    cohort_mid = case_when(
      cohort == "<1930"      ~ 1924,
      cohort == "1930–1939"  ~ 1934.5,
      cohort == "1940–1949"  ~ 1944.5,
      cohort == "1950–1959"  ~ 1954.5,
      cohort == "1960–1969"  ~ 1964.5,
      cohort == "1970–1979"  ~ 1974.5,
      cohort == "1980+"      ~ 1985,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(cohort_mid))

# Функція побудови когортно-часової таблиці для одного виміру
make_cell_table <- function(df, var_name) {
  df %>%
    filter(!is.na(.data[[var_name]])) %>%
    group_by(wave_num, survey_yr, cohort, cohort_mid) %>%
    summarise(
      n_cell = n(),
      w_sum  = sum(weight),
      share  = w_mean(.data[[var_name]], weight),
      .groups = "drop"
    ) %>%
    filter(n_cell >= 10) %>%
    mutate(
      y_logit = to_logit(share),
      # Додаємо помірну ширину сценарію (±0.35 на логіт-шкалі), щоб інтервал
      # враховував як статистичну похибку, так і історичну невизначеність змін
      scen_sd = 0.35
    )
}

# ------------------------------------------------------------------------------
# 5.1. ПРОГНОЗ ДО 2036 РОКУ ДЛЯ BELIEVING, BELONGING ТА PRACTICE (З ДІАПАЗОНОМ)
# ------------------------------------------------------------------------------

# Орієнтовні ваги когорт у дорослому населенні до 2036 року (можна скоригувати
# під демографічні оцінки за потреби; сума автоматично нормується до 1)
proj_2036_grid <- tibble(
  cohort     = factor(c("<1930", "1930–1939", "1940–1949", "1950–1959",
                        "1960–1969", "1970–1979", "1980+"),
                      levels = levels(hun$cohort)),
  cohort_mid = c(1924, 1934.5, 1944.5, 1954.5, 1964.5, 1974.5, 1985),
  survey_yr  = 2036,
  pop_weight = c(0.00, 0.01, 0.05, 0.14, 0.19, 0.21, 0.40)
) %>%
  mutate(pop_weight = pop_weight / sum(pop_weight))

forecast_dimension_2036 <- function(df, var_name, dim_label) {
  cells <- make_cell_table(df, var_name)
  
  # Зважена регресія на логіт-шкалі: тренд у часі (survey_yr) + когортний тренд (cohort_mid)
  fit <- lm(y_logit ~ survey_yr + cohort_mid, data = cells, weights = w_sum)
  
  pred_raw <- predict(fit, newdata = proj_2036_grid, se.fit = TRUE)
  
  # Стандартна похибка прогнозу + сценарний допуск невизначеності
  se_tot <- sqrt(pred_raw$se.fit^2 + cells$scen_sd[1]^2)
  z_crit <- qnorm(0.90) # 80% прогнозний діапазон (10-й..90-й перцентилі)
  
  by_coh <- proj_2036_grid %>%
    mutate(
      Dimension = dim_label,
      fit_mid   = from_logit(pred_raw$fit),
      fit_low   = from_logit(pred_raw$fit - z_crit * se_tot),
      fit_high  = from_logit(pred_raw$fit + z_crit * se_tot)
    )
  
  # Агрегований показник по Угорщині у 2036 році (зважений за когортами)
  agg <- by_coh %>%
    summarise(
      Dimension  = dim_label,
      Target_Year = 2036,
      Point_Est  = sum(pop_weight * fit_mid),
      Range_Low  = sum(pop_weight * fit_low),
      Range_High = sum(pop_weight * fit_high),
      .groups    = "drop"
    )
  
  list(by_cohort = by_coh, aggregate = agg, model = fit)
}

dims <- c(
  believing = "Believing",
  belonging = "Belonging",
  practice  = "Practice"
)

fc_results <- imap(dims, ~ forecast_dimension_2036(model_df, .y, .x))

forecast_2036_summary <- map_dfr(fc_results, "aggregate")
forecast_2036_cohorts <- map_dfr(fc_results, "by_cohort")

cat("\n=== ПРОГНОЗ ДО 2036 РОКУ ДЛЯ УГОРЩИНИ (З 80% ДІАПАЗОНОМ) ===\n")
print(kable(
  forecast_2036_summary %>%
    mutate(
      `Прогноз (точка)` = percent(Point_Est, accuracy = 0.1),
      `Нижня межа`      = percent(Range_Low, accuracy = 0.1),
      `Верхня межа`     = percent(Range_High, accuracy = 0.1),
      `Діапазон`        = paste0(percent(Range_Low, accuracy = 0.1), " – ",
                                 percent(Range_High, accuracy = 0.1))
    ) %>%
    select(Dimension, Target_Year, `Прогноз (точка)`, `Діапазон`)
))

# ------------------------------------------------------------------------------
# 5.2. BACK-CAST (САМОПЕРЕВІРКА НА НАЯВНІЙ ХВИЛІ WVS 5)
# Навчаємо модель лише на хвилях 1 та 3 і прогнозуємо хвилю 5 (2005–2009)
# ------------------------------------------------------------------------------

backcast_dimension <- function(df, var_name, dim_label, target_wave = 5) {
  cells <- make_cell_table(df, var_name)
  
  train_cells <- cells %>% filter(wave_num < target_wave)
  test_cells  <- cells %>% filter(wave_num == target_wave)
  
  # Фактичне агреговане значення у цільовій хвилі (наприклад, WVS 5)
  actual_agg <- df %>%
    filter(wave_num == target_wave, !is.na(.data[[var_name]])) %>%
    summarise(actual = w_mean(.data[[var_name]], weight)) %>%
    pull(actual)
  
  fit_bc <- lm(y_logit ~ survey_yr + cohort_mid, data = train_cells, weights = w_sum)
  
  # Середній рік опитування у цільовій хвилі для кожної когорти
  pred_grid <- test_cells %>%
    mutate(w_share = w_sum / sum(w_sum))
  
  pr <- predict(fit_bc, newdata = pred_grid, se.fit = TRUE)
  se_tot <- sqrt(pr$se.fit^2 + 0.30^2)
  z_crit <- qnorm(0.90)
  
  pred_grid <- pred_grid %>%
    mutate(
      pred_mid  = from_logit(pr$fit),
      pred_low  = from_logit(pr$fit - z_crit * se_tot),
      pred_high = from_logit(pr$fit + z_crit * se_tot)
    )
  
  pred_point <- sum(pred_grid$w_share * pred_grid$pred_mid)
  pred_low   <- sum(pred_grid$w_share * pred_grid$pred_low)
  pred_high  <- sum(pred_grid$w_share * pred_grid$pred_high)
  
  tibble(
    Dimension     = dim_label,
    Target_Wave   = paste0("WVS ", target_wave),
    Actual_Share  = actual_agg,
    Backcast_Est  = pred_point,
    Range_Low     = pred_low,
    Range_High    = pred_high,
    Abs_Error_pp  = abs(pred_point - actual_agg) * 100, # похибка у в.п.
    Bias_pp       = (pred_point - actual_agg) * 100,      # зміщення у в.п.
    In_Range      = (actual_agg >= pred_low) & (actual_agg <= pred_high),
    cohort_detail = list(pred_grid)
  )
}

backcast_results <- imap_dfr(dims, ~ backcast_dimension(model_df, .y, .x, target_wave = 5))

cat("\n=== САМОПЕРЕВІРКА (BACK-CAST ХВИЛІ WVS 5 НА ОСНОВІ WVS 1 ТА WVS 3) ===\n")
print(kable(
  backcast_results %>%
    select(-cohort_detail) %>%
    mutate(
      Actual_Share = percent(Actual_Share, accuracy = 0.1),
      Backcast_Est = percent(Backcast_Est, accuracy = 0.1),
      Range        = paste0(percent(Range_Low, accuracy = 0.1), " – ",
                            percent(Range_High, accuracy = 0.1)),
      Abs_Error_pp = round(Abs_Error_pp, 1),
      Bias_pp      = round(Bias_pp, 1)
    ) %>%
    select(Dimension, Target_Wave, Actual_Share, Backcast_Est, Range, Abs_Error_pp, Bias_pp, In_Range)
))

# ------------------------------------------------------------------------------
# 5.3. ВІЗУАЛІЗАЦІЯ ПРОГНОЗУ ДО 2036 РОКУ ТА BACK-CAST
# ------------------------------------------------------------------------------

# Об'єднуємо фактичні хвилі (1, 3, 5) та прогноз на 2036 рік
hist_for_plot <- by_wave %>%
  mutate(
    Year = case_when(
      grepl("1981", wave_label) ~ 1982,
      grepl("1994", wave_label) ~ 1998,
      grepl("2005", wave_label) ~ 2009,
      TRUE ~ NA_real_
    ),
    Type = "Факт (WVS)"
  ) %>%
  pivot_longer(c(Believing, Belonging, Practice), names_to = "Dimension", values_to = "Point_Est") %>%
  mutate(Range_Low = Point_Est, Range_High = Point_Est)

fc_for_plot <- forecast_2036_summary %>%
  mutate(Year = Target_Year, Type = "Прогноз (2036)") %>%
  select(Year, Type, Dimension, Point_Est, Range_Low, Range_High)

plot_fc_df <- bind_rows(
  hist_for_plot %>% select(Year, Type, Dimension, Point_Est, Range_Low, Range_High),
  fc_for_plot
) %>%
  mutate(Dimension = factor(Dimension, levels = c("Believing", "Belonging", "Practice")))

p_forecast_2036 <- ggplot(plot_fc_df, aes(x = Year, y = Point_Est, color = Dimension, fill = Dimension)) +
  geom_ribbon(data = filter(plot_fc_df, Year >= 2009),
              aes(ymin = Range_Low, ymax = Range_High), alpha = 0.18, color = NA) +
  geom_line(data = filter(plot_fc_df, Type == "Факт (WVS)"),
            aes(group = Dimension), linewidth = 1.1) +
  geom_segment(
    data = plot_fc_df %>%
      group_by(Dimension) %>%
      summarise(
        x_start = Year[Type == "Факт (WVS)" & Year == max(Year[Type == "Факт (WVS)"])],
        y_start = Point_Est[Type == "Факт (WVS)" & Year == max(Year[Type == "Факт (WVS)"])],
        x_end   = Year[Type == "Прогноз (2036)"],
        y_end   = Point_Est[Type == "Прогноз (2036)"],
        .groups = "drop"
      ),
    aes(x = x_start, y = y_start, xend = x_end, yend = y_end),
    linetype = "dashed", linewidth = 1.0
  ) +
  geom_point(size = 3) +
  geom_errorbar(data = filter(plot_fc_df, Type == "Прогноз (2036)"),
                aes(ymin = Range_Low, ymax = Range_High), width = 1.5, linewidth = 0.9) +
  facet_wrap(~ Dimension, ncol = 3) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_color_manual(values = dim_colors) +
  scale_fill_manual(values = dim_colors) +
  labs(
    title    = "Прогноз релігійності в Угорщині до 2036 року (з діапазоном)",
    subtitle = "Фактичні хвилі WVS (1982–2009) та когортно-часовий прогноз на 2036 р. (80% інтервал)",
    x        = "Рік",
    y        = "Частка респондентів (%)"
  ) +
  theme_socio +
  theme(legend.position = "none")

# Графік самоперевірки (Back-cast WVS 5): Факт vs Прогноз із діапазоном
p_backcast <- backcast_results %>%
  select(-cohort_detail) %>%
  mutate(Dimension = factor(Dimension, levels = c("Believing", "Belonging", "Practice"))) %>%
  ggplot(aes(x = Dimension)) +
  geom_linerange(aes(ymin = Range_Low, ymax = Range_High, color = Dimension),
                 linewidth = 3.5, alpha = 0.35) +
  geom_point(aes(y = Backcast_Est, color = Dimension), size = 4, shape = 17) +
  geom_point(aes(y = Actual_Share), color = "black", size = 3.5, shape = 16) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  scale_color_manual(values = dim_colors) +
  labs(
    title    = "Back-cast самоперевірка на хвилі WVS 5 (факт vs. прогноз)",
    subtitle = "Чорна точка = факт у WVS 5; трикутник і смуга = back-cast та діапазон (на базі WVS 1 та 3)",
    x        = "Вимір релігійності",
    y        = "Частка респондентів (%)"
  ) +
  theme_socio +
  theme(legend.position = "none")

print(p_forecast_2036)
print(p_backcast)

# Збереження таблиць та графіків прогнозу й самоперевірки
write_csv(forecast_2036_summary, file.path(out_dir, "forecast_hungary_2036_summary.csv"))
write_csv(forecast_2036_cohorts, file.path(out_dir, "forecast_hungary_2036_by_cohort.csv"))
write_csv(backcast_results %>% select(-cohort_detail), file.path(out_dir, "backcast_wvs5_evaluation.csv"))

ggsave(file.path(out_dir, "05_forecast_2036.png"), p_forecast_2036, width = 12, height = 5, dpi = 300)
ggsave(file.path(out_dir, "06_backcast_wvs5.png"), p_backcast, width = 8, height = 5, dpi = 300)

