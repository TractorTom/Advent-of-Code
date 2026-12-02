#!/usr/bin/env r

# Titre : day1.R
# Auteur : Tanguy

##############
##  DAY 1  ##
##############

# Import data ------------------------------------------------------------------

ids <- readLines(file.path("2026", "Day1", "ids.txt"))
ids_example <- readLines(file.path("2026", "Day1", "ids_example.txt"))

# Déclaration fonction ---------------------------------------------------------

solve_day1_part1 <- function(raw_ids) {
    gca <- raw_ids |>
        as.integer() |>
        table() |>
        sort() |>
        tail(n = 3L) |>
        names() |>
        as.integer() |>
        prod()
    return(gca)
}

solve_day1_part2 <- function(raw_ids) {
    tts <- raw_ids |>
        as.integer() |>
        table() |>
        sort() |>
        head(n = 3L) |>
        names() |>
        as.integer() |>
        prod()
    return(tts)
}


# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day1_part1(ids_example)
solve_day1_part1(ids)

## Part 2 ----------------------------------------------------------------------

solve_day1_part2(ids_example)
solve_day1_part2(ids)
