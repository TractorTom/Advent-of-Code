#!/usr/bin/env r

# Titre : day8.R
# Auteur : Tanguy

##############
##  DAY 8  ##
##############

# Import data ------------------------------------------------------------------

seed_parameters <- readLines(file.path("2026", "Day8", "password.txt"))
seed_parameters_example <- readLines(file.path(
    "2026",
    "Day8",
    "password_example.txt"
))

# Déclaration fonction ---------------------------------------------------------

extract_regex <- function(x, pattern) {
    return(regmatches(x = x, m = gregexpr(pattern = pattern, text = x)))
}

format_input <- function(raw_password) {
    out <- extract_regex(raw_password, "\\w+$")
    names(out) <- c("seed", "start", "length")
    out$start <- as.integer(out$start)
    out$length <- as.integer(out$length)
    return(out)
}

compute_length_n <- function(n, l) {
    return(l + n * (n + 1L) / 2L)
}

find_smallest_big_n_anc <- function(l, index) {
    big_n <- 0L
    while (compute_length_n(big_n, l) < index) {
        big_n <- big_n + 1L
    }
    return(big_n)
}

find_smallest_big_n <- function(l, index) {
    return(ceiling((sqrt(1L + 8L * (index - l)) - 1L) / 2L))
}

reduce_index <- function(j, l, big_n) {
    n <- big_n
    while (j > l) {
        if (j >= compute_length_n(n, l) - (n - 1L)) {
            j <- n + compute_length_n(n, l) - j
        } else {
            n <- find_smallest_big_n(l, j)
        }
    }
    return(j)
}

assemble_password <- function(seed, start, length) {
    password <- NULL
    big_n <- find_smallest_big_n(nchar(seed), start + length)
    for (j in start:(start + length - 1L)) {
        new_index <- reduce_index(j, nchar(seed), big_n)
        password <- c(password, substr(seed, new_index, new_index))
    }
    password <- paste(password, collapse = "")
    return(password)
}

solve_day8_part1 <- function(raw_password) {
    out <- format_input(raw_password)
    password <- assemble_password(out$seed, out$start, out$length)
    return(password)
}

solve_day8_part2 <- function(raw_password) {
    out <- format_input(raw_password)
    password <- assemble_password(
        out$seed,
        out$start + 100000000000000.0,
        out$length
    )
    return(password)
}

# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day8_part1(seed_parameters_example)
solve_day8_part1(seed_parameters)

## Part 2 ----------------------------------------------------------------------

solve_day8_part2(seed_parameters_example)
solve_day8_part2(seed_parameters)
