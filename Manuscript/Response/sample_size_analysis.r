library(dplyr)
library(tidyverse)
library(ggplot2)

raw_nymphs <- read.csv("Maine_Nymphs_Raw.csv")

raw_nymphs_no_agg_samples <- raw_nymphs[is.na(raw_nymphs$ndays),]

raw_nymphs_agg_samples <- raw_nymphs[!is.na(raw_nymphs$ndays),]

png(filename = "../../Figures/biasfigure1.png", 
    width = 8, height = 6, bg = "white", res = 400, units = "in")

# these are the ones without individual sampling points
plot(raw_nymphs_agg_samples$nymperhr ~ raw_nymphs_agg_samples$ndays,
     xlab = "number of sampling days", 
     ylab = "nymphs per hour")
abline(lm(raw_nymphs_agg_samples$nymperhr ~ raw_nymphs_agg_samples$ndays), lty = "dashed")
text(x = 1, y = 158, labels = "y = 0.56*ndays + 6.8", pos = 4)
summary.lm(lm(raw_nymphs_agg_samples$nymperhr ~ raw_nymphs_agg_samples$ndays))
# non-significant line

dev.off()

bootstrapped_county_averages_1 <- matrix(nrow = 21, ncol = 100)
bootstrapped_county_averages_2 <- matrix(nrow = 21, ncol = 100)
bootstrapped_county_averages_5 <- matrix(nrow = 21, ncol = 100)
bootstrapped_county_averages_10 <- matrix(nrow = 21, ncol = 100)
bootstrapped_county_averages_all <- matrix(nrow = 21, ncol = 100)


for (sample in 1:100) {
  new_df <- raw_nymphs_no_agg_samples %>%
    group_by(county, year) %>%
    slice_sample(n=100) %>%
    summarise(avg_nymphs = mean(Nymphs))
  
  bootstrapped_county_averages_all[, sample] <- new_df$avg_nymphs
  
}

county <- 20
county_sampled <- data.frame("n1" = bootstrapped_county_averages_1[county, ],
               "n2" = bootstrapped_county_averages_2[county, ],
               "n5" = bootstrapped_county_averages_5[county, ],
               "n10" = bootstrapped_county_averages_10[county, ],
               "all" = bootstrapped_county_averages_all[county, ])

boxplot(county_sampled)


bootstrapped_county_averages_1 <- as.data.frame(bootstrapped_county_averages_1)
bootstrapped_county_averages_2 <- as.data.frame(bootstrapped_county_averages_2)
bootstrapped_county_averages_5 <- as.data.frame(bootstrapped_county_averages_5)
bootstrapped_county_averages_10 <- as.data.frame(bootstrapped_county_averages_10)
bootstrapped_county_averages_all <- as.data.frame(bootstrapped_county_averages_all)
  
bootstrapped_county_averages_1$county <- new_df$county
bootstrapped_county_averages_1$year <- new_df$year
bootstrapped_county_averages_1$samples <- rep(x = "1", 21)
bootstrapped_county_averages_2$county <- new_df$county
bootstrapped_county_averages_2$year <- new_df$year
bootstrapped_county_averages_2$samples <- rep(x = "2", 21)
bootstrapped_county_averages_5$county <- new_df$county
bootstrapped_county_averages_5$year <- new_df$year
bootstrapped_county_averages_5$samples <- rep(x = "5", 21)
bootstrapped_county_averages_10$county <- new_df$county
bootstrapped_county_averages_10$year <- new_df$year
bootstrapped_county_averages_10$samples <- rep(x = "10", 21)
bootstrapped_county_averages_all$county <- new_df$county
bootstrapped_county_averages_all$year <- new_df$year  
bootstrapped_county_averages_all$samples <- rep(x = "all", 21)

df_list <- list(bootstrapped_county_averages_1, bootstrapped_county_averages_2, 
                bootstrapped_county_averages_5, bootstrapped_county_averages_10,
                bootstrapped_county_averages_all)

bootstrapped_county_averages <- df_list %>% 
  reduce(full_join)

bootstrapped_county_averages_long <- bootstrapped_county_averages |>
  pivot_longer(
    cols = starts_with("V"),
    names_to = NULL,
    values_to = "nymphshr",
    values_drop_na = FALSE
  )

bootstrapped_county_averages_long$year <- as.factor(bootstrapped_county_averages_long$year)
bootstrapped_county_averages_long$county <- as.factor(bootstrapped_county_averages_long$county)
bootstrapped_county_averages_long$samples <- factor(bootstrapped_county_averages_long$samples, levels = c("1", "2", "5", "10", "all"))

bootstrapped_county_averages_long[bootstrapped_county_averages_long$county == "Oxford", ]$nymphshr <- NA
bootstrapped_county_averages_long[bootstrapped_county_averages_long$county == "Somerset", ]$nymphshr <- NA
bootstrapped_county_averages_long[bootstrapped_county_averages_long$county == "Penobscot", ]$nymphshr <- NA

ggplot(data = subset(bootstrapped_county_averages_long, !is.na(nymphshr)), mapping = aes(x = samples, y = nymphshr)) +
  facet_wrap(~ county) +
  stat_boxplot(aes(fill = year), coef = 2000000) +
  # geom_boxplot(aes(fill = year)) + 
  coord_cartesian(ylim=c(0, 60))

ggsave(filename = "../../Figures/biasfigure2.png", width = 8, height = 8, dpi = 400, units = "in")
