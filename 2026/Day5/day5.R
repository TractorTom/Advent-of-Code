#!/usr/bin/env r

# Titre : day5.R
# Auteur : Tanguy

##############
##  DAY 5  ##
##############

# Import data ------------------------------------------------------------------

buttons <- readLines(file.path("2026", "Day5", "buttons.txt"))
buttons_example <- readLines(file.path("2026", "Day5", "buttons_example.txt"))

# Déclaration fonction ---------------------------------------------------------

oct <- function(n) {
    if (n == 0L) {
        return(0L)
    }
    puissance <- floor(log(n) / log(8L)) + 1L
    nb <- 0L
    for (k in rev(seq_len(puissance) - 1L)) {
        v <- 0L
        while (n >= (v + 1L) * 8L**k) {
            v <- v + 1L
        }
        nb <- nb * 10L + v
        n <- n - v * 8L**k
    }
    return(nb)
}

bksp <- function(n) {
    return(n %/% 10L)
}

mult <- function(a) {
    fun <- function(n) {
        return(a * n)
    }
    return(fun)
}

div <- function(a) {
    fun <- function(n) {
        return(n %/% a)
    }
    return(fun)
}

replace <- function(a, b) {
    fun <- function(n) {
        return(as.integer(gsub(
            x = as.character(n),
            pattern = a,
            replacement = b,
            fixed = TRUE
        )))
    }
    return(fun)
}

append <- function(a) {
    fun <- function(n) {
        return(n * 10L + a)
    }
    return(fun)
}

create_fun <- function(button) {
    if (button == "[oct]") {
        return(oct)
    } else if (button == "[bksp]") {
        return(bksp)
    } else if (grepl(x = button, pattern = "->", fixed = TRUE)) {
        return(replace(
            as.integer(substr(button, 2L, 2L)),
            as.integer(substr(button, 5L, 5L))
        ))
    } else if (grepl(x = button, pattern = "/", fixed = TRUE)) {
        return(div(as.integer(substr(button, 3L, 3L))))
    } else if (grepl(x = button, pattern = "*", fixed = TRUE)) {
        return(mult(as.integer(substr(button, 3L, 3L))))
    } else {
        return(append(as.integer(substr(button, 2L, 2L))))
    }
}

create_list_fun <- function(raw_buttons) {
    data_buttons <- strsplit(raw_buttons, split = " ", fixed = TRUE) |>
        unlist()
    return(lapply(data_buttons, create_fun))
}

solve_day5_part1 <- function(raw_buttons) {
    actions <- create_list_fun(raw_buttons)
    list_nb <- NULL
    combinaisons <- expand.grid(
        seq_along(actions),
        seq_along(actions),
        seq_along(actions)
    )
    for (k in seq_len(nrow(combinaisons))) {
        new_nb <- 0L |>
            actions[[combinaisons[k, 1L]]]() |>
            actions[[combinaisons[k, 2L]]]() |>
            actions[[combinaisons[k, 3L]]]()
        list_nb <- c(list_nb, new_nb)
    }
    return(sum(unique(list_nb)))
}

solve_day5_part2 <- function(raw_buttons) {
    actions <- create_list_fun(raw_buttons)
    list_nb <- rep(FALSE, 10000L)
    new_nb <- 0L
    while (length(new_nb) > 0L) {
        list_nb[new_nb + 1L] <- TRUE
        nb_to_examine <- new_nb
        new_nb <- NULL
        for (k in nb_to_examine) {
            new_nb <- c(
                new_nb,
                vapply(actions, FUN = \(f) f(k), FUN.VALUE = integer(1L))
            )
        }
        new_nb <- unique(new_nb)
        new_nb <- new_nb[new_nb < 10000L]
        new_nb <- new_nb[!list_nb[new_nb + 1L]]
    }
    return(sum(which(list_nb) - 1L))
}


# Execution --------------------------------------------------------------------

## Part 1 ----------------------------------------------------------------------

solve_day5_part1(buttons_example)
solve_day5_part1(buttons)

## Part 2 ----------------------------------------------------------------------

solve_day5_part2(buttons_example)
solve_day5_part2(buttons)
