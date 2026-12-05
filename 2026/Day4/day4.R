#!/usr/bin/env r

# Titre : day4.R

##############
##  DAY 4  ##
##############

# Import data ------------------------------------------------------------------

barcodes <- readLines(file.path("2026", "Day4", "barcode.txt"))
barcodes_example <- readLines(file.path("2026", "Day4", "barcode_example.txt"))
barcodes_example2 <- readLines(file.path(
    "2026",
    "Day4",
    "barcode_example2.txt"
))

# Déclaration fonction ---------------------------------------------------------

count_min_instruction <- function(barcode) {
    barcode <- barcode |>
        gsub(pattern = "?", replacement = " ", fixed = TRUE) |>
        trimws() |>
        gsub(pattern = " ", replacement = "?", fixed = TRUE)
    if (!nzchar(barcode)) {
        return(1L)
    }
    barcode <- strsplit(barcode, split = "", fixed = TRUE) |> unlist()
    for (id in seq_along(barcode)) {
        pattern <- barcode[seq_len(id)]
        cond <- TRUE
        pos <- 1L
        while (cond && pos <= length(barcode)) {
            new_pos <- (pos - 1L) %% id + 1L
            theo_char <- pattern[new_pos]
            real_char <- barcode[pos]
            if (theo_char == "?") {
                if (real_char != "?") {
                    pattern[new_pos] <- real_char
                }
            } else if (!real_char %in% c("?", theo_char)) {
                cond <- FALSE
            }
            pos <- pos + 1L
        }
        if (cond) {
            return(id)
        }
    }
}

solve_day4_part1 <- function(data_barcodes) {
    required_instructions <- vapply(
        X = data_barcodes,
        FUN = count_min_instruction,
        FUN.VALUE = integer(1L)
    )
    return(sum(required_instructions))
}

solve_day4_part2 <- function(data_barcodes) {
    data_barcodes <- paste(data_barcodes, collapse = "")
    return(count_min_instruction(data_barcodes))
}

# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day4_part1(barcodes_example)
solve_day4_part1(barcodes)

## Part 2 ----------------------------------------------------------------------

solve_day4_part2(barcodes_example2)
solve_day4_part2(barcodes)
