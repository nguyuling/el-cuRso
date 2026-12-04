setup <- function(deck) {
  DECK <- deck
  
  DEAL <- function() { # draw a card
    card <- deck[1, ] # draw the first card
    assign("deck", deck[-1, ], envir = parent.env(environment())) # remove first card from the deck
    card # display first card
  }
  
  SHUFFLE <- function() { # shuffle the deck
    random <- sample(1:52, size = 52) # generate a random order
    assign("deck", DECK[random, ], envir = parent.env(environment())) # update deck using the random order
  }
  
  list(deal = DEAL, shuffle = SHUFFLE)
}

cards <- setup(deck)
deal <- cards$deal
shuffle <- cards$shuffle

shuffle()
deal()
deal()

# war game
deck2 <- deck
deck2 <- shuffle(deck)
deck2$value[deck2$face == "ace"] <- 14

# hearts game
deck3 <- deck
deck3$value <- 0
deck3$value[deck3$suit == "hearts"] <- 1
deck3$value[deck3$suit == "spades" & deck3$face == "queen"] <- 13

# blackjack
deck4 <- deck
facecard <- deck4$face %in% c("king", "queen", "jack")
deck4$value[facecard] <- 10
deck4$value[deck4$face == "ace"] <- NA







