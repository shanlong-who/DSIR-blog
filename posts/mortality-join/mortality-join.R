# Compare national under-five mortality rates from WHO GHO and UN SDG.
# Tested with DSIR 1.0.0 on 23 December 2026. Live records can change.
# Install once if needed: install.packages("DSIR")

library(DSIR)
packageVersion("DSIR")
who <- gho_data("MDG_0000000007", area = "PHL", backend = "legacy",
                year_from = 2022, year_to = 2023,
                keep_dimensions = TRUE, keep_metadata = TRUE)
un <- sdg_data("3.2.1", area = "PHL", series = "SH_DYN_MORT",
               year_from = 2022, year_to = 2023,
               keep_dimensions = TRUE, keep_metadata = TRUE)
stopifnot(isTRUE(dsir_metadata(who)$result$complete),
          isTRUE(dsir_metadata(un)$result$complete))

table(who$year)
table(un$year)
with(who, table(dim1, dim3))
unique(un[, c("dim_age", "dim_sex", "attr_units", "data_source")])
naive <- merge(as.data.frame(who), as.data.frame(un), by = c("iso3", "year"))
nrow(naive)

keys <- c("iso3", "year", "value_num")
w <- subset(as.data.frame(who), dim1 == "SEX_BTSX" &
            dim2 == "AGEGROUP_YEARSUNDER5" & dim3 == "WEALTHQUINTILE_TOTL")
u <- subset(as.data.frame(un), dim_sex == "BOTHSEX" & dim_age == "<5Y" &
            dim_reporting_type == "G" & attr_units == "PER_1000_LIVE_BIRTHS")

# Require one finite national estimate per requested year in each table.
for (x in list(w, u)) {
  stopifnot(nrow(x) == 2L, all(x$iso3 == "PHL"), setequal(x$year, 2022:2023),
            all(is.finite(x$value_num)))
}
paired <- merge(w[keys], u[keys], by = c("iso3", "year"),
                suffixes = c(".who", ".un"))
paired

dsir_citation(who)
dsir_citation(un)
citation("DSIR")
