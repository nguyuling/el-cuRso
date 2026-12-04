library(ggplot2)
library(viridis)

locations.palette <- viridis(3)
smoking.palette <- inferno(2, begin = 0.5, direction = -1)
years.palette <- mako(2, begin = 0.4, end = 0.9, direction = -1)
genes.palette <- plasma(4)

ggplot(data = experiment, mapping = aes(x = birthweight)) # create a blank canvas

ggplot(data = experiment, mapping = aes(x = birthweight, fill = location)) +
    geom_histogram(binwidth = 0.25) +
    scale_fill_manual(values = locations.palette) +
    facet_wrap(~year, nrow = 2)
    
