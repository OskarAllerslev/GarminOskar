# Pakker (kør install.packages(...) første gang)
# install.packages(c("dplyr","stringr","tidyr","ggplot2","corrplot"))
library(dplyr); library(stringr); library(tidyr); library(ggplot2); library(corrplot)

# ----- 0) DATA -----
# Antag at dit data hedder 'sleep' (som i dit screenshot). Ellers: sleep <- sleep2
df <- sleep

# ----- 1) Hjælper: konverter varighedstekst til minutter -----
parse_duration_min <- function(x){
  h <- stringr::str_match(x, "(\\d+)\\s*h")[,2]; h <- ifelse(is.na(h), 0L, as.integer(h))
  m <- stringr::str_match(x, "(\\d+)\\s*m(?:in)?")[,2]; m <- ifelse(is.na(m), 0L, as.integer(m))
  out <- h*60L + m
  ifelse(h + m == 0, NA_integer_, out)
}

# Konverter relevante varigheder (hvis de findes)
df <- df %>%
  mutate(
    duration_min       = if ("Duration" %in% names(.)) parse_duration_min(Duration) else NA_integer_,
    deep_sleep_min     = if ("Deep Sleep Duration" %in% names(.)) parse_duration_min(`Deep Sleep Duration`) else NA_integer_,
    light_sleep_min    = if ("Light Sleep Duration" %in% names(.)) parse_duration_min(`Light Sleep Duration`) else NA_integer_,
    rem_sleep_min      = if ("REM Duration" %in% names(.)) parse_duration_min(`REM Duration`) else NA_integer_,
    awake_min          = if ("Awake Time" %in% names(.)) parse_duration_min(`Awake Time`) else NA_integer_
  )

# Andele (procenter) af søvnstadier
df <- df %>%
  mutate(
    deep_pct  = 100 * deep_sleep_min  / duration_min,
    light_pct = 100 * light_sleep_min / duration_min,
    rem_pct   = 100 * rem_sleep_min   / duration_min,
    awake_pct = 100 * awake_min       / duration_min
  )

# ----- 2) Hurtige nøgletal -----
quick_summary <- df %>%
  summarise(
    n_nights        = sum(!is.na(duration_min)),
    mean_score      = mean(Score, na.rm = TRUE),
    mean_duration_m = mean(duration_min, na.rm = TRUE),
    mean_rhr        = if ("Resting Heart Rate" %in% names(.)) mean(`Resting Heart Rate`, na.rm = TRUE) else NA_real_,
    mean_hrv        = if ("HRV Status" %in% names(.)) mean(`HRV Status`, na.rm = TRUE) else NA_real_,
    mean_spo2       = if ("Pulse Ox" %in% names(.)) mean(`Pulse Ox`, na.rm = TRUE) else NA_real_
  )
print(quick_summary)

# ----- 3) Plot: søvnlængde vs. score -----
ggplot(df, aes(x = duration_min, y = Score)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Søvnlængde (minutter)", y = "Sleep Score", title = "Søvnlængde vs. Sleep Score")

# ----- 4) Plot: hvilepuls vs. score (hvis tilgængelig) -----
if ("Resting Heart Rate" %in% names(df)) {
  ggplot(df, aes(x = `Resting Heart Rate`, y = Score)) +
    geom_point() +
    geom_smooth(method = "lm", se = TRUE) +
    labs(x = "Hvilepuls (bpm)", y = "Sleep Score", title = "Hvilepuls vs. Sleep Score")
}

# ----- 5) Plot: HRV vs. score (hvis tilgængelig) -----
if ("HRV Status" %in% names(df)) {
  ggplot(df, aes(x = `HRV Status`, y = Score)) +
    geom_point() +
    geom_smooth(method = "lm", se = TRUE) +
    labs(x = "HRV (Garmin-indeks)", y = "Sleep Score", title = "HRV vs. Sleep Score")
}

# ----- 6) Plot: søvnstadier (andele) som stacked bar pr. nat -----
stage_df <- df %>%
  select(date = `Sleep Score 4 Weeks`, deep_pct, light_pct, rem_pct, awake_pct) %>%
  pivot_longer(-date, names_to = "stage", values_to = "pct") %>%
  mutate(stage = factor(stage, levels = c("deep_pct","light_pct","rem_pct","awake_pct"),
                        labels = c("Deep","Light","REM","Awake")))

ggplot(stage_df, aes(x = date, y = pct, fill = stage)) +
  geom_col() +
  labs(x = "Dato", y = "Procent af søvn", fill = "Stadie",
       title = "Fordeling af søvnstadier pr. nat") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ----- 7) Korrelations-heatmap (numeriske kolonner) -----
num_df <- df %>%
  select(where(is.numeric)) %>%
  # fjern stærkt collineare procentkolonner hvis de skaber støj (valgfrit)
  select(-matches("^awake_pct$"), everything())

if (ncol(num_df) >= 2) {
  cmat <- cor(num_df, use = "pairwise.complete.obs")
  corrplot(cmat, method = "color", type = "upper", tl.col = "black", tl.srt = 45)
}

# ----- 8) Lille, hurtig regressionsmodel (valgfri) -----
# Juster formularen efter hvilke kolonner du har
model <- lm(Score ~ duration_min + `Resting Heart Rate` + `HRV Status` + `Pulse Ox` + Respiration,
            data = df)
summary(model)
