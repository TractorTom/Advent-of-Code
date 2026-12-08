#!/usr/bin/env r

# Titre : day8.R
# Auteur : Tanguy

##############
##  DAY 8  ##
##############


# Import data ------------------------------------------------------------------

seed_parameters <- readLines(file.path("2026", "Day8", "password.txt"))
seed_parameters_example <- readLines(file.path("2026", "Day8", "password_example.txt"))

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
    return(l + n * (n + 1) / 2)
}

find_smallest_big_n_anc <- function(l, index) {
    big_N <- 0
    while (compute_length_n(big_N, l) < index) {
        big_N <- big_N + 1
    }
    return(big_N)
}

find_smallest_big_n <- function(l, index) {
    return(ceiling((sqrt(1 + 8 * (index - l)) - 1) / 2))
}

reduce_index <- function(j, l, big_N) {
    n <- big_N
    while (j > l) {
        if (j >= compute_length_n(n, l) - (n - 1)) {
            j <- n + compute_length_n(n, l) - j
        } else {
            n <- find_smallest_big_n(l, j)
        }
    }
    return(j)
}

assemble_password <- function(Seed, start, length) {
    password <- NULL
    big_N <- find_smallest_big_n(nchar(Seed), start + length)
    for (j in start:(start + length - 1)) {
        new_index <- reduce_index(j, nchar(Seed), big_N)
        password <- c(password, substr(Seed, new_index, new_index))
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
    password <- assemble_password(out$seed, out$start + 100000000000000, out$length)
    return(password)
}

# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day8_part1(seed_parameters_example)
solve_day8_part1(seed_parameters)

## Part 2 ----------------------------------------------------------------------

solve_day8_part2(seed_parameters_example)
solve_day8_part2(seed_parameters)
