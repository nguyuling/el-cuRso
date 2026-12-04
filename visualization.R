library(ggplot2)
library(viridis)

locations.palette <- viridis(3)
smoking.palette <- inferno(2, begin = 0.5, direction = -1)
years.palette <- mako(2, begin = 0.4, end = 0.9, direction = -1)
genes.palette <- plasma(4)

ggplot(data = experiment, mapping = aes(x = birthweight)) # create a blank canvas

# 2x1 histogram plot of location vs birthweight
experiment %>%
    ggplot(mapping = aes(x = birthweight, fill = location)) +
        geom_histogram(binwidth = 0.25) +
        scale_fill_manual(values = viridis(3)) +
        facet_wrap(~year, nrow = 2) +
        labs(x = "birth weight (kg)", fill = "Hospital", tag = "fig. 1",
             caption = "Birth weights by year, color-coded by delivery location.",
             alt = "Pair of histograms displaying the distribution of birth weights of infants born at General Hospital, Memorial Hospital, and Silver Hill Medical Center in 1967 and 1968.")

# 3x2 histogram plot of location vs birthweight
experiment %>%
    ggplot(mapping = aes(x = birthweight, fill = location)) +
        geom_histogram(binwidth = 0.25) +
        scale_fill_manual(values = viridis(3)) +
        facet_grid(location~year) +
        labs(x = "birth weight (kg)", y = "births") +
        theme_bw() +
        theme(legend.title = element_blank())

# density plot of smoker vs birthweight
experiment %>%
    ggplot(mapping = aes(x = birthweight, fill = smoker)) +
        geom_density(alpha = 0.5) +
        scale_fill_manual(values = inferno(2, begin = 0.5, direction = -1)) +
        labs(x = "birth weight (kg)", y = "maternal smoking in pregnancy") +
        theme_bw() +
        theme(legend.title = element_blank())

# scatter plot of maternal_cig vs birthweight
experiment %>%
    filter(smoker == TRUE) %>%
    ggplot(mapping = aes(x = maternal.cigarettes, y = weeks.gestation, color = birthweight)) +
        geom_point() +
        labs(x = "maternal cigarettes / day", y = "gestation age at birth (weeks)", color = "birth weight (kg)") +
        scale_color_viridis(option = "inferno", begin = 0.4) +
        theme_bw() +
        theme(legend.title = element_blank())

# vertical box plot of smoker vs birthweight
experiment %>%
    ggplot(mapping = aes(x = smoker, y = birthweight, fill = smoker)) +
        geom_boxplot() +
        scale_fill_manual(values = inferno(2, begin = 0.5, direction = -1)) +
        scale_x_discrete(labels = c("non-smoking in pregnancy", "cigarette smoking in pregnancy")) + # label for discrete data
        guides(fill = "none") +
        labs(y = "birth weight (kg)") +
        theme_bw() + 
        theme(axis.title.x = element_blank(), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

# horizontal box plot of smoker vs birthweight
experiment %>%
    ggplot(mapping = aes(x = smoker, y = birthweight, fill = smoker)) +
        geom_boxplot() +
        scale_fill_manual(values = inferno(2, begin = 0.5, direction = -1)) +
        scale_x_discrete(labels = c("non-smoking in pregnancy", "cigarette smoking in pregnancy")) +
        guides(fill = "none") +
        labs(y = "birth weight (kg)") +
        coord_flip() + # swap cartesian axes
        theme_bw() +
        theme(axis.title.y = element_blank())

# 2x2 violin plot of smoker vs miRNA expression
experiment %>%
    pivot_longer(cols = c(`miR-16`, `miR-21`, `miR-146a`, `miR-182`), names_to = "gene.id", values_to = "expression") %>%
    ggplot(mapping = aes(x = smoker, y = expression, fill = smoker)) +
        geom_violin() +
        scale_fill_manual(values = inferno(2, begin = 0.5, direction = -1)) +
        scale_x_discrete(labels = c("non-smoker", "smoker")) +
        facet_wrap(~gene.id, nrow = 2) +
        guides(fill = "none") + # remove legend
        labs(x = "maternal tobacco use in pregnancy", y = "miRNA expression") +
        theme_bw()

# 2x2 scatter plot of maternal_cig vs miRNA expression, with color and shape dots location and low_birthweight
experiment %>%
    pivot_longer(cols = c(`miR-16`, `miR-21`, `miR-146a`, `miR-182`), names_to = "gene.id", values_to = "expression") %>%
    ggplot(mapping = aes(x = maternal.cigarettes, y = expression, color = location, shape = low.birthweight)) +
        geom_point() +
        scale_color_manual(values = viridis(3)) +
        scale_shape_manual(values = c(16, 17), # 16 is filled circle, 17 is filled triangle
                           labels = c("< 2.72 kg", ">= 2.72 kg")) + # label for the 2 shapes
        facet_wrap(~ gene.id, nrow = 2) +
        labs(x = "Maternal cigarettes / day", y = "miRNA expression") +
        theme_bw() +
        theme(legend.title = element_blank())

# quantile plot of gestation_weeks vs birth weight with smoker category
experiment %>%
    ggplot(mapping = aes(x = weeks.gestation, y = birthweight, linetype = smoker)) +
        geom_quantile(quantiles = c(0.25, 0.5, 0.75), color = "black") +
        labs(x = "gestational age (weeks)", y = "birth weight (kg)", linetype = "smoker") +
        coord_cartesian(xlim = c(33, 35), ylim = c(1.5, 3.5)) + # set axes limit to zoom in on the data
        theme_bw()

# scatter plot and trend line of gestation_weeks vs birth weight with maternal smoker category
experiment %>%
    ggplot(mapping = aes(x = weeks.gestation, y = birthweight, color = smoker)) +
        geom_point() +
        geom_smooth(alpha = 0.2) +
        labs(x = "gestational age (weeks)", y = "birth weight (kg)", color = "maternal tabacco use",
             caption = "birthweight increases with gestational age for infants born to both smokers and non-smokers.") +
        scale_color_manual(values = inferno(2, begin = 0.5, direction = -1)) +
        theme_bw() +
        theme(plot.caption = element_text(hjust = 0))

experiment %>%
    group_by(year, smoker) %>%
    summarise(mean.birthweight = mean(birthweight),
              sd.birthweight = sd(birthweight)) %>%
    ggplot(mapping = aes(x = as.factor(year), y = mean.birthweight, fill = smoker)) +
        geom_col(position = position_dodge2(preserve = "single")) + # bar plot 
        geom_errorbar(mapping = aes(ymin = mean.birthweight - sd.birthweight, # error bar using sd
                                    ymax = mean.birthweight + sd.birthweight),
                      position = position_dodge2(preserve = "single")) +
        scale_fill_manual(values = inferno(2, begin = 0.5, direction = -1)) + # set bar colour
        labs(x = "birth year", y = "birth weight (kg)", fill = "maternal smoking") +
        theme_bw()