# Creation of the `palmer_penguins` data set and of the files of the app.
# Source: datasets::penguins (included in R since version 4.5.0),
# data of Gorman, Williams and Fraser (2014), CC0 licence.
# To run once, from the root of the project:
#   source("data-raw/palmer_penguins.R")

palmer_penguins <- data.frame(
  species     = datasets::penguins$species,      # target: Adelie, Chinstrap, Gentoo
  island      = datasets::penguins$island,       # categorical: Biscoe, Dream, Torgersen
  bill_len    = datasets::penguins$bill_len,     # bill length (mm)
  bill_dep    = datasets::penguins$bill_dep,     # bill depth (mm)
  flipper_len = datasets::penguins$flipper_len,  # flipper length (mm)
  body_mass   = datasets::penguins$body_mass,    # body mass (g)
  sex         = datasets::penguins$sex           # categorical: female, male (with NA)
)

# 1. R version of the data set (folder data/): usable with data(palmer_penguins)
usethis::use_data(palmer_penguins, overwrite = TRUE)

# 2. Text files (tab separator) for the Shiny application
dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)

#    a. The complete data set, for the "load a file" demo
write.table(palmer_penguins, "inst/extdata/palmer_penguins.txt",
            sep = "\t", row.names = FALSE, quote = FALSE, na = "")

#    b. 12 complete penguins WITHOUT the species, for the "predict a file" demo
set.seed(2026)
complete <- which(stats::complete.cases(palmer_penguins))
new_rows <- sort(sample(complete, 12))
write.table(palmer_penguins[new_rows, -1], "inst/extdata/palmer_penguins_new.txt",
            sep = "\t", row.names = FALSE, quote = FALSE)
