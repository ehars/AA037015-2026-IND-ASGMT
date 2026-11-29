library(haven)

hrs_full <- read_dta("randhrs1992_2022v2_STATA/randhrs1992_2022v2.dta")
print(object.size(hrs_full), units = 'auto')

research_cols <- c(
  "hhidpn",
  "r16iwstat",
  "r16agey_b",
  "r16oopmd",
  "r16wtresp",
  "h16itot",
  "r16shlt",
  "r16adl5a"
)

matched_cols <- names(hrs_full)[match(tolower(research_cols), tolower(names(hrs_full)))]
hrs_scoped <- hrs_full[, matched_cols, drop = FALSE]
names(hrs_scoped) <- research_cols
print(object.size(hrs_scoped), units = 'auto')

write.csv(hrs_scoped, "hrs_scoped.csv", row.names = FALSE)
