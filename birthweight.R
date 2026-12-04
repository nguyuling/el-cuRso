# load csv into data frame
birthweight <- read.csv("birthweight.csv")

# data frame subsetting
birthweight[1, 5] # return value located at row 1 and col 5
birthweight[c(1, 5)] # return vector of cols 1 & 5
birthweight[c(1, 7, 29), c(1, 5)] # return selected rows and cols
colnames(birthweight) # return header row
birthweight[c(1, 3, 5:13), -c(13:16)] # return selected rows and exclude selected cols
birthweight[c("maternal.cigarettes", "birthweight")] # return selected cols by colnames
birthweight[c(1, 3, 5:13), c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
                             TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)] # use logical vector to select cols
birthweight$length[1] # return row 1 of col length
birthweight$length[c(1, 2)] # return rows 1 & 2 of col length

# basic stats
c(min(birthweight$paternal.age, na.rm = TRUE), max(birthweight$paternal.age, na.rm = TRUE))

mean(birthweight$maternal.age)

birthweight$maternal.age[which.max(birthweight$maternal.cigarettes)]

mean(birthweight$maternal.prepregnant.weight[birthweight$low.birthweight == TRUE]) > 
    mean(birthweight$maternal.prepregnant.weight[birthweight$low.birthweight == FALSE])

birthweight[birthweight$head.circumference > 35, c("length", "weeks.gestation", "maternal.height", "paternal.height")]
# logical subsetting followed by cols subsetting

birthweight$smoker <- birthweight$smoker == "yes"

mean(birthweight$birthweight[birthweight$geriatric.pregnancy])

table(birthweight$geriatric.pregnancy, birthweight$low.birthweight) # confusion matrix table

chisq.test(birthweight$geriatric.pregnancy, birthweight$low.birthweight) # chi-squared test

unlist(strsplit(birthweight$birth.date, split = "/"))

apply(birthweight[, c("maternal.cigarettes", "paternal.cigarettes")], 1, sum) # 1 sum by row
apply(birthweight[, c("maternal.cigarettes", "paternal.cigarettes")], 2, sum) # 2 sum by col

mapply(sum, birthweight$maternal.cigarettes, birthweight$paternal.cigarettes)
# apply function to selected vectors

tapply(birthweight$maternal.cigarettes, birthweight$paternal.cigarettes, mean)
# group by 2nd vector, then perform function on the 1st vector

lapply(strsplit(birthweight$birth.date, split = "/"), '[[', 1)
# apply function to each element of a list

sapply(strsplit(birthweight$birth.date, split = "/"), '[[', 1)
# simplified the list of lapply

split_MMDDYYYY <- function(date_vector) {
    date_list = lapply(seq(1:3), function(i) {
        as.integer(sapply(strsplit(date_vector, split = "/"), '[[', i))
    })
    names(date_list) = c("month", "day", "year")
    as.data.frame(do.call("cbind", date_list))
}

split_MMDDYYYY(birthweight$birth.date)

mean(birthweight$birthweight[birthweight$weeks.gestation < 37]) <
    mean(birthweight$birthweight[birthweight$weeks.gestation >= 37])

cat(mean(birthweight$maternal.cigarettes), " : ", mean(birthweight$paternal.cigarettes, na.rm = TRUE))

cor.test(birthweight$maternal.height, birthweight$paternal.height, use = "complete.obs")
plot(birthweight$maternal.height, birthweight$paternal.height,
     xlab = "Maternal height", ylab = "Paternal height", main = "Mother vs Father Height")
abline(lm(paternal.height ~ maternal.height, data = birthweight), lwd = 2)

birthweight$parental.height <- birthweight$maternal.height + birthweight$paternal.height
cor.test(birthweight$parental.height, birthweight$length, use = "complete.obs")
plot(birthweight$parental.height, birthweight$length,
     xlab = "Parental height", ylab = "Baby height", main = "Parents vs Baby Height")
abline(lm(length ~ parental.height, data = birthweight), lwd = 2)

miRNA <- as.data.frame(t(miRNA)) # transpose the data frame
miRNA$ID <- gsub("sample.", "", rownames(miRNA)) # assign the number from rownames to new id col
experiment <- merge(birthweight, miRNA)