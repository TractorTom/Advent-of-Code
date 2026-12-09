#!/usr/bin/env r

# Titre : day7.R
# Auteur : Tanguy

##############
##  DAY 7  ##
##############

# Import data ------------------------------------------------------------------

volcano <- readLines(file.path("2026", "Day7", "volcano.txt"))
volcano_example <- readLines(file.path("2026", "Day7", "volcano_example.txt"))


# Déclaration fonction ---------------------------------------------------------

library("dplyr")

extract_regex <- function(x, pattern) {
    return(regmatches(x = x, m = gregexpr(pattern = pattern, text = x)))
}

format_quantum <- function(raw_volcano) {
    nb_eq <- 0L

    # Position at
    cond <- grepl(raw_volcano, pattern = "at", fixed = TRUE)
    coord <- extract_regex(raw_volcano[cond], "\\d+,\\d+") |>
        unlist() |>
        strsplit(split = ",", fixed = TRUE) |>
        lapply(as.integer)
    loc <- extract_regex(raw_volcano[cond], "^[A-Z]+") |> as.character()
    nb_eq <- length(loc)
    quantum_at <- data.frame(
        eq = rep(seq_along(loc), times = 2L),
        weight = rep(c(1L, -1L), each = length(loc))
    )
    quantum_at$value <- c(as.list(loc), coord)

    # Position from
    cond <- grepl(raw_volcano, pattern = "from", fixed = TRUE)
    coord <- extract_regex(raw_volcano[cond], "\\+?-?\\d+,\\+?-?\\d+") |>
        unlist() |>
        strsplit(split = ",", fixed = TRUE) |>
        lapply(as.integer)
    loc <- extract_regex(raw_volcano[cond], "^[A-Z]+") |> as.character()
    from <- extract_regex(raw_volcano[cond], "[A-Z]+$") |> as.character()
    quantum_from <- data.frame(
        eq = rep(nb_eq + seq_along(loc), times = 3L),
        weight = rep(c(1L, -1L, -1L), each = length(loc))
    )
    quantum_from$value <- c(as.list(loc), as.list(from), coord)
    nb_eq <- nb_eq + length(loc)

    # Position between
    cond <- grepl(raw_volcano, pattern = "between", fixed = TRUE)
    between <- extract_regex(raw_volcano[cond], "[A-Z]+ and [A-Z]+$") |>
        as.character() |>
        strsplit(split = " and ", fixed = TRUE) |>
        do.call(what = rbind)
    loc <- extract_regex(raw_volcano[cond], "^[A-Z]+") |> as.character()
    from <- extract_regex(raw_volcano[cond], "[A-Z]+$") |> as.character()
    quantum_between <- data.frame(
        eq = rep(nb_eq + seq_along(loc), times = 3L),
        weight = rep(c(1.0, -1.0 / 2.0, -1.0 / 2.0), each = length(loc)),
        value = c(loc, between[, 1L], between[, 2L])
    )

    quantum <- rbind(quantum_at, quantum_from, quantum_between)
    quantum$loc <- ifelse(
        test = sapply(quantum$value, is.character),
        as.character(quantum$value),
        ""
    )

    return(quantum)
}

replace <- function(quantum, loc, lines) {
    loc_lines <- which(quantum$loc == loc)
    for (k in loc_lines) {
        new_lines <- lines
        new_lines$eq <- quantum$eq[k]
        new_lines$weight <- new_lines$weight * quantum$weight[k]
        quantum <- rbind(quantum, new_lines)
    }
    return(quantum[-loc_lines, ])
}

clean <- function(quantum) {
    quantum <- summarise(quantum, weight = sum(weight), .by = c(eq, value, loc))
    quantum <- quantum[quantum$weight != 0.0, ]
    eq_to_remove <- names(which(!tapply(nzchar(quantum$loc), quantum$eq, any)))
    return(quantum[!quantum$eq %in% eq_to_remove, ])
}

solve_my_pb <- function(quantum, repere = "SHOVEL") {
    id_repere <- unique(quantum$eq[quantum$loc == repere])
    to_determine <- quantum$loc[
        quantum$loc != repere & nzchar(quantum$loc) & quantum$eq == id_repere
    ]

    while (length(to_determine) > 0L) {
        loc <- to_determine[1L]
        id <- quantum$eq[quantum$loc == loc & quantum$eq != id_repere][1L]
        lines <- quantum[quantum$loc != loc & quantum$eq == id, ]
        weight <- quantum$weight[quantum$loc == loc & quantum$eq == id]
        lines$weight <- lines$weight / -weight
        quantum <- quantum |>
            replace(loc = loc, lines = lines) |>
            clean()
        quantum <- quantum[quantum$eq != id, ]
        to_determine <- c(to_determine, lines$loc[nzchar(lines$loc)])
        to_determine <- to_determine[to_determine %in% quantum$loc]
    }
    return(quantum[quantum$eq == id_repere, ])
}

reduce_eq <- function(terms) {
    lapply(seq_len(nrow(terms)), \(k) terms$weight[[k]] * terms$value[[k]]) |>
        Reduce(f = `+`)
}

solve_day7_part1 <- function(raw_volcano) {
    quantum <- format_quantum(raw_volcano)
    out <- solve_my_pb(quantum, repere = "SHOVEL")
    out <- out[]
    out$weight <- -out$weight
    return(toString(reduce_eq(out[!nzchar(out$loc), ])))
}
solve_day7_part2 <- function(raw_volcano) {
    quantum <- format_quantum(raw_volcano)
    out <- solve_my_pb(quantum, repere = "X")
    out$weight <- -out$weight
    return(toString(reduce_eq(out[!nzchar(out$loc), ])))
}


# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day7_part1(volcano_example)
solve_day7_part1(volcano)

## Part 2 ----------------------------------------------------------------------

solve_day7_part2(volcano)
