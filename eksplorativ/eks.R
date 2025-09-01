
data <- Activities <- read_csv("data/Activities.csv",
                                    col_types = cols(`Avg HR` = col_double(),
                                                               `Max HR` = col_double(), `Aerobic TE` = col_double(),
                                                               `Avg Bike Cadence` = col_double(),
                                                               `Moving Time` = col_double()))
