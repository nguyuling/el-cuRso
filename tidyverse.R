birthweight <- read.csv("birthweight.csv")
miRNA <- read.csv("miRNA.csv")
miRNA <- as.data.frame(t(miRNA)) # transpose the data frame
miRNA$ID <- gsub("sample.", "", rownames(miRNA)) # assign the number from rownames to new id col
experiment <- merge(birthweight, miRNA)
experiment <- experiment %>% rename("miR-16" = V1, "miR-21" = V2, "miR-146a" = V3, "miR-182" = V4)
experiment$smoker <- experiment$smoker == "yes"
experiment <- experiment %>%
    separate(col = birth.date, sep = "[/]", into = c("month", "day", "year")) # separate col into cols

# among low birthweight, subset cols, and add col
experiment %>%
    filter(low.birthweight == TRUE) %>%
    select(birth.date, length, birthweight, smoker) %>% # subsetting cols
    mutate(d = birthweight / length) # add col

# confusion matrix table between smoker and birthweight
experiment %>%
    group_by(smoker, low.birthweight) %>% # group col
    summarize(mean.birthweight = mean(birthweight)) # summarize the col

# select top 5 birthweight among smokers and non-smokers and show selected cols 
experiment %>%
    group_by(smoker) %>%
    select(smoker, birthweight, length, head.circumference, weeks.gestation) %>% # select cols
    slice_max(order_by = birthweight, n = 5) # select top 5 birthweight

# among low birthweight, select cols, and make pivot table
experiment %>%
    filter(low.birthweight == TRUE) %>%
    select(smoker, `miR-16`, `miR-21`, `miR-146a`, `miR-182`, ID) %>%
    pivot_longer(cols = c(`miR-16`, `miR-21`, `miR-146a`, `miR-182`),
                 names_to = "gene",
                 values_to = "expression") %>%
    pivot_wider(id_cols = c(ID, smoker),
                names_from = gene,
                values_from = expression)