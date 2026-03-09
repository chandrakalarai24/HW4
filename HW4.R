library(ggplot2)
library(MASS)
cars93 <- MASS::Cars93
ggplot(cars93, aes(x = Price, y = Fuel.tank.capacity)) +
  geom_point(color = "grey60") +
  geom_smooth(se = FALSE, method = "loess", formula = y ~ x, color = "#0072B2") +
  scale_x_continuous(
    name = "price (USD)",
    breaks = c(20, 40, 60),
    labels = c("$20,000", "$40,000", "$60,000")
  ) +
  scale_y_continuous(name = "fuel-tank capacity\n(US gallons)")

#Figure 1: Linear Model (lm)
ggplot(cars93, aes(x = Price, y = Fuel.tank.capacity)) +
  geom_point(color = "grey60") +
  geom_smooth(method = "lm", se = TRUE, color = "#8fe388") +
  scale_x_continuous(name = "price (USD)", breaks = c(20, 40, 60), labels = c("$20,000", "$40,000", "$60,000")) +
  scale_y_continuous(name = "fuel-tank capacity\n(US gallons)") +
  labs(title = "Smoothing Method: lm") +
  theme(plot.title = element_text(size = 14, color = "#8fe388"))

# Figure 2: Generalized Linear Model (glm)
ggplot(cars93, aes(x = Price, y = Fuel.tank.capacity)) +
  geom_point(color = "grey60") +
  geom_smooth(method = "glm", se = TRUE, color = "#fe8d6d") +
  scale_x_continuous(name = "price (USD)", breaks = c(20, 40, 60), labels = c("$20,000", "$40,000", "$60,000")) +
  scale_y_continuous(name = "fuel-tank capacity\n(US gallons)") +
  labs(title = "Smoothing Method: glm") +
  theme(plot.title = element_text(size = 14, color = "#fe8d6d"))

# Figure 3: Generalized Additive Model (gam)
ggplot(cars93, aes(x = Price, y = Fuel.tank.capacity)) +
  geom_point(color = "grey60") +
  geom_smooth(method = "gam", se = TRUE, color = "#7c6bea") +
  scale_x_continuous(name = "price (USD)", breaks = c(20, 40, 60), labels = c("$20,000", "$40,000", "$60,000")) +
  scale_y_continuous(name = "fuel-tank capacity\n(US gallons)") +
  labs(title = "Smoothing Method: gam") +
  theme(plot.title = element_text(size = 14, color = "#7c6bea"))

# Question 5: 
library(dplyr)
library(lubridate)
library(tidyr)

load("C:/Users/ckrai/Desktop/Winter 2026/Data visualization/Slides12Rscripts_Data/Slides12Rscripts_Data/preprint_growth.rda") #please change the path if needed
head(preprint_growth)
preprint_growth %>% filter(archive == "bioRxiv") %>%
  filter(count > 0) -> biorxiv_growth
preprints<-preprint_growth %>% filter(archive %in%
                                        c("bioRxiv", "arXiv q-bio", "PeerJ Preprints")) %>%filter(count > 0) %>%
  mutate(archive = factor(archive, levels = c("bioRxiv", "arXiv q-bio", "PeerJ Preprints")))
preprints_final <- filter(preprints, date == ymd("2017-01-01"))
ggplot(preprints) +
  aes(date, count, color = archive, fill = archive) +
  geom_line(size = 1) +
  scale_y_continuous(
    limits = c(0, 600), expand = c(0, 0),
    name = "preprints / month",
    sec.axis = dup_axis( #this part is for the second y axis
      breaks = preprints_final$count, #and we use the counts to position our labels
      labels = c("arXivq-bio", "PeerJPreprints", "bioRxiv"),
      name = NULL)
  ) +
  scale_x_date(name = "year",
               limits = c(min(biorxiv_growth$date), ymd("2017-01-01"))) +
  scale_color_manual(values = c("#0072b2", "#D55E00", "#009e73"),
                     name = NULL) +
  theme(legend.position = "none")

#(a) Create preprint_full: count > 0 and year > 2004
preprint_full <- preprint_growth %>%
  drop_na() %>%
  filter(count > 0, year(date) > 2004)

# (b) Filter for "bioRxiv" and "F1000Research"
preprints_sub <- preprint_full %>%
  filter(archive %in% c("bioRxiv", "F1000Research"))

# (c, d, e, f) Generate the Line Graph for two time series
ggplot(preprints_sub, aes(x = date, y = count, color = archive)) +
  geom_line(linewidth = 1) + 
  # (c) Assign requested hex colors
  scale_color_manual(values = c("bioRxiv" = "#7c6bea", "F1000Research" = "#fe8d6d")) +
  # (e) Start x-axis from Feb 2014
  scale_x_date(
    limits = c(as.Date("2014-02-01"), max(preprints_sub$date)), 
    name = "year"
  ) +
  # (f) Add Title
  labs(title = "Preprint Counts", y = "preprints / month") +
  # (d) Legend to the right
  theme(legend.position = "right")
