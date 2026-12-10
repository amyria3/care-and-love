# Written by CLAUDE, abgebrochen weil die testthat Installation nicht auf Anhieb geklappt hat.
# Prüft, dass jede Gap-Klasse im R-Code auch in www/style.css existiert.
# Ablage: tests/testthat/test-gap-classes.R
# Ausführen im Projektordner: testthat::test_dir("tests/testthat")

library(testthat)

projekt <- normalizePath(file.path("..", ".."))

# Erlaubte Gap-Klassen aus der CSS-Datei
css_datei <- file.path(projekt, "www", "style.css")
css <- paste(readLines(css_datei, warn = FALSE), collapse = "\n")
erlaubt <- unique(sub("^\\.", "", regmatches(css, gregexpr("\\.gap-[A-Za-z0-9_-]+", css))[[1]]))

# Alle R-Dateien im Projekt (ohne Tests)
r_dateien <- list.files(projekt, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
r_dateien <- r_dateien[!grepl("tests", r_dateien)]

test_that("Die CSS-Datei enthält Gap-Klassen", {
  expect_gt(length(erlaubt), 0)
})

test_that("Jedes gap-Argument nennt eine Gap-Klasse aus der CSS-Datei", {
  for (datei in r_dateien) {
    code <- paste(readLines(datei, warn = FALSE), collapse = "\n")
    treffer <- regmatches(code, gregexpr("gap\\s*=\\s*\"[^\"]*\"", code))[[1]]
    werte <- sub("^gap\\s*=\\s*\"([^\"]*)\"$", "\\1", treffer)
    for (wert in werte) {
      expect(
        wert %in% erlaubt,
        sprintf("Unbekannte Gap-Klasse \"%s\" in %s", wert, basename(datei))
      )
    }
  }
})