# Optional. Rebuild the analysis extract from the team's cleaned CSV.
library(readr)
fields <- c("package_id", "donor", "donor_group", "measure", "aid_type_general",
            "year_month", "value_eur", "delivered_eur", "dist_moscow_km", "gdp_2022_eur_bn")
raw <- read_csv("kiel_full.csv", show_col_types = FALSE)
stopifnot(nrow(raw) == 3348, all(fields %in% names(raw)))
dir.create("data", showWarnings = FALSE)
write_csv(raw[fields], "data/aid.csv")
