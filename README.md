# Foster Lab Pizza Club 2026 🍕

Analyses of the Foster Lab pizza club's ratings of pizza spots around Philadelphia.
The result is an HTML page you can scroll through: `pizza_club.html`.

**To see the results:** download `pizza_club.html` and open it in your browser.

**To remake the page:** open `pizza_club.Rmd` in RStudio and click Knit. It uses the
cleaned ratings in `data/pizza_club_2026_clean.csv`.
You'll need these R packages: `readxl`, `dplyr`, `stringr`, `readr`, `knitr`,
`rmarkdown`, `htmltools` and `jsonlite`.

## Adding new ratings

The original form responses have full names, so they are not on GitHub. Keep them in
`data/pizza_club_2026.xlsx` on your own computer. With that file there, knitting also
remakes the cleaned ratings (first names only). For a new year, save the responses under a
new name and update the two file names at the top of `pizza_club.Rmd`.

- **New pizza spot:** add it to `clean_spot()` in `pizza_club.Rmd` and to
  `data/pizza_spots.csv` (address and map location).
- **Quotes and awards:** these were picked by hand, so choose new ones for a new year.
  Knitting stops with an error if a quote isn't in the comments, or if the ratings no
  longer support most of the awards.
- **Pizza drawings:** the code is in `R/pizza_art.R`.
