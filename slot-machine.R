# ————————————— Plat Slot Machine ————————————————
# get slots
get_symbols <- function() {
    wheel <- c("DD", "7", "BBB", "BB", "B", "C", "0")
    symbols <- sample(wheel, size = 3, replace = TRUE, prob = c(0.03, 0.03, 0.06, 0.1, 0.25, 0.01, 0.52))
}

# calculate prize for each slot
get_prize <- function(symbols) {
    # identify case
    cherries <- sum(symbols == "C")
    diamonds <- sum(symbols == "DD")
    slots <- symbols[symbols != "DD"]
    same <- length(unique(slots)) == 1
    bars <- slots %in% c("B", "BB", "BBB")
    
    # get prize
    if (diamonds == 3) {
        prize <- 100
    } else if (same) { # three of a kind
        payouts <- c("7" = 80, "BBB" = 40, "BB" = 25, "B" = 10, "C" = 10, "0" = 0)
        prize <- unname(payouts[slots[1]])
    } else if (all(bars)) { # all bars
        prize <- 5
    } else if (cherries > 0) { # contain cherries
        prize <- c(0, 2, 5)[cherries + 1]
    } else {
        prize <- 0
    }
    
    # double for each diamond
    prize * 2 ^ diamonds
}

# get slot and calculate its prize
play <- function() {
    symbols <- get_symbols()
    prize <- get_prize(symbols)
    
    # set attribute named symbols to prize and assign symbols to it
    attr(prize, "symbols") <- symbols
    prize
    
    # use structure function to set attribute named symbols to prize
    # structure(prize, symbols = symbols, class = "slots")
}

# format slot display
slot_display <- function(prize) {
    symbols <- attr(prize, "symbols") # extract symbols
    symbols <- paste(symbols, collapse = " ") # collapse symbols in a single string
    string <- paste(symbols, prize, sep = "\n$") # combine symbols with prize as a string
    cat(string) # display character string in console without quotes
}

# play the slot machine
slot_display(play())


# ————————————— Calculate Expected Prize ————————————————
# look up table of all symbols and their probability 
wheel <- c("DD" = 0.03, "7" = 0.03, "BBB" = 0.06, "BB" = 0.1, "B" = 0.25, "C" = 0.01, "0" = 0.52)

# data frame of possible slots
slot <- expand.grid(symbol1 = names(wheel), symbol2 = names(wheel), symbol3 = names(wheel), stringsAsFactors = FALSE)

# calculate probability for each slot
slot$prob1 <- wheel[slot$symbol1]
slot$prob2 <- wheel[slot$symbol2]
slot$prob3 <- wheel[slot$symbol3]
slot$prob <- slot$prob1 * slot$prob2 * slot$prob3

# calculate prize for each slot
slot$prize = NA
for (i in 1:nrow(slot)) {
    symbols <- c(slot[i, 1], slot[i, 2], slot[i, 3])
    slot$prize[i] <- score(symbols)
}

# calculate expected prize
sum(slot$prob * slot$prize)


# ————————————— Calculate Cost Needed Before Broke ————————————————
play_till_broke <- function(start_with) {
    cash <- start_with
    n <- 0
    while (cash > 0) {
        cash <- cash - 1 + play()
        n <- n + 1
    }
    n
}

play_till_broke <- function(start_with) {
    cash <- start_with
    n <- 0
    repeat {
        cash <- cash - 1 + play()
        n <- n + 1
        if (cash <= 0) {
            break
        }
    }
    n
}

play_till_broke(100)



