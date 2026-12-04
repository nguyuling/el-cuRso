# 1 ATOMIC VECTOR
double <- c(1, 2, 3, 4, 5, 6) # type: double
int <- c(1:6) # type: integer
text <- c("ace", "hearts") # type: character
logic <- c(TRUE, FALSE) # type: logical
comp <- c(1 + 1i, 1 + 2i, 1 + 3i) # type: complex
raw <- raw(3) # type: raw

length(double) # number of items in the vector
typeof(double) # data type of the items in vector
class(double) # data type of the vector
names(double) <- c("uno", "dos", "tres", "cuatro", "cinco", "seis") # name of each item
attributes(double) # display names

# 2 ARRAY AND MATRIX
dim(double) <- c(2, 3) # transform vector to n-array
ar <- array(double, dim = c(1, 2, 3)) # transform vector to array
m <- matrix(double, nrow = 2, byrow = TRUE) # transform vector to matrix

class(m) # data type of the array / matrix

# 3 DATES AND TIMES
now <- Sys.time() # current time

# 4 FACTORS
f <- factor(c("male", "female", "female", "male")) # transform vector to factor

typeof(f) # integer vector
attributes(f) # levels: categories | class: factor
as.character(f) # change type from int to char
as.logical(1) # change type from numeric to logical (true)
as.numeric(FALSE) # change type from logical to numeric (0)

# 5 LISTS
l = list(1:3, "text", list(TRUE, FALSE)) # list groups R objects (integer, numeric, character, vector, list)

# 6 DATA FRAMES
df <- data.frames(num = c("ace", "six", "seven"),
                  suit = c("hearts", "spades", "clubs"),
                  value = c(1, 6, 7)) # df stores vectors of equal length as columns

typeof(df) # list
class(df) # data.frame
str(df) # vectors with characters string are stored as factors

# 7 R NOTATION
# positive integers
deck[1, 1] # return vector of the first item's first column
deck[1, 1, drop = FALSE] # return df of the first item's first column
deck[c(1, 2), c(1, 2, 3)] # return df of the first & second items' all 3 columns
# negative integers
deck[-(2:52), 1:3] # return df excluding rows 2-52
# zero
deck[0, 0] # return an empty df
# blank spaces
deck[1, ] # return df of the first item's all 3 columns
# logical values
deck[1, c(TRUE, TRUE, FALSE)] # return df of the first item's first 2 columns
# names
deck[ , "value"] # return vector of the column named value

# 8 DOLLAR SIGN & SQUARE BRACKET
deck$value # return vector of the column named value
mean(deck$value) # return mean value of the column named value
deck$value[c(13, 26, 39, 52)] <- c(14, 14, 14, 14) # change the value of of cards at selected rows
deck$value[deck$face == "ace"] <- 14 # change the value of cards with face of ace
deck$new <- 1:52 # add new column and assign value
deck$new <- NULL # remove the column named new
deck

l <- list(num = c(1, 2),
     logic = TRUE,
     str = c("a", "b", "c"))
l[1] # return list of the first item
l$num # return vector of the item named num
sum(l$num) # can perform arithmetic operation on the list
l[[1]] # return vector of the first item if items are unnamed

# 9 CHANGING VALUES OF VECTOR
vec <- c(0, 0, 0, 0, 0, 0)
vec[1] <- 1000 # change first value
vec[c(2, 3)] <- c(1, 1) # change second and third values using vector
vec[4:6] <- vec[4:6] + 2 # change fourth to sixth values using addition
vec[7] <- 0 # add seventh value to the vector
# 1000 1 1 2 2 2 0

# 10 LOGICAL OPERATORS
1 > 2 # F
1 > c(0, 1, 2) # T F F
c(1, 2, 3) == c(3, 2, 1) # F T F

# %in% check if each value on the left side appear in the right side vector
1 %in% c(3, 4, 5) # F
c(1, 2) %in% c(3, 4, 5) # F F
c(1, 2, 3) %in% c(3, 4, 5) # F F T
c(1, 2, 3, 4) %in% c(3, 4, 5) # F F T T

# 11 LOGICAL OPERATORS
a <- c(1, 2, 3)
b <- c(1, 2, 3)
c <- c(1, 2, 4)
a == b # T T T
b == c # T T F
a == b & b == c # T T F

w <- c(-1, 0, 1)
x <- c(5, 15)
y <- "February"
z <- c("Monday", "Tuesday", "Friday")
w > 0 # F F T
x > 10 & x < 20 # F T
y == "February" # T
z %in% c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday") # T T T

# 12 MISSING INFORMATION
vec <- c(1, 2, 3, NA)
mean(vec) # NA
mean(vec, na.rm = TRUE) # 2
is.na(vec) # F F F T

# 13 LOOPS
# for loop
df <- data.frame("month" = c("January", "February", "March"),
                 "meses" = c("Enero", "Febrero", "Marzo"),
                 "num" = c(1, 2, 3))
n <- 0
for (value in 1:nrow(df)) {
    n <- n + 1
}

# while loop
cash <- 100
while (cash > 0) {
    cash <- cash - 1
}

# repeat and break
repeat {
    cash <- cash - 1
    if (cash <= 0) {
        break
    }
}

# 14 SPEED
# vectorized <- logical tests, subsetting, element-wise execution

# compare elapsed time between loop and vectorized method
abs_loop <- function(vec){ for (i in 1:length(vec)) { if (vec[i] < 0) { vec[i] <- -vec[i] } } }
abs_sets <- function(vec){
    negs <- vec < 0
    vec[negs] <- vec[negs] * -1
}
long <- rep(c(-1, 1), 5000000)
system.time(abs_loop(long)) # elapsed time: 0.433
system.time(abs_sets(long)) # elapsed time: 0.055
system.time(abs(long))      # elapsed time: 0.003

# manipulate elements of vector using logical test
vec <- c(1, -2, 3, -4, 5, -6, 7, -8, 9, -10)
vec < 0 # return a boolean vector of the logical testing
vec[vec < 0] # return a vector of negative values (by using logical testing to subset the vector)
vec[vec < 0] <- vec[vec < 0] * -1 # assign abs value to the neg values (by using element-wise execution)
vec

# use lookup table (vectorized method) to assign value for each element in a vector
vec <- c("DD", "C", "7", "B", "BB", "BBB", "0")
change_vec <- function(vec) {
    map <- c("DD" = "joker", "C" = "ace", "7" = "king", "B" = "queen", "BB" = "jack", "BBB" = "ten", "0" = "nine")
    unname(map[vec])
}
change_vec(vec)
