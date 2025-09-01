

sleep <- read_csv(
  "data/Sleep.csv",
  na = c("", "NA", "--"),
  locale = locale(decimal_mark = ".", grouping_mark = ","),
  show_col_types = FALSE
)

parse_duration_min <- function(x){
  h <- str_match(x, "(\\d+)\\s*h")[,2]
  m <- str_match(x, "(\\d+)\\s*m(?:in)?")[,2]
  h <- ifelse(is.na(h), 0L, as.integer(h))
  m <- ifelse(is.na(m), 0L, as.integer(m))
  out <- h*60L + m
  ifelse(h + m == 0, NA_integer_, out)
}

sleep2 <- sleep %>%
  mutate(
    Duration        = parse_duration_min(Duration)
  ) %>%
  dplyr::filter(Score > 0, !is.na(Score))

plot(sleep2$Score, sleep2$Duration)


ggplot(sleep2, aes(x = Duration, y = Score)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Søvnlængde (min)", y = "Sleep Score")

# Korrelationsmatrix på numeriske variable
library(corrplot)
nums <- sleep2 %>% select(where(is.numeric))
corrplot(cor(nums, use="pairwise.complete.obs"), method="color")
