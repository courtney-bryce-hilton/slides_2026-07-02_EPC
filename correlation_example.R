

set.seed(42)
library(tidyverse)
library(here)

n <- 30
target_r <- 0.8

# Generate x, then build y as a mix of x (signal) and noise
x <- rnorm(n)
e <- rnorm(n)
y <- target_r * x + sqrt(1 - target_r^2) * e

# Check the achieved correlation (will be near, not exactly, 0.8 due to sampling)
cor(x, y)

# Quick look
plot(x, y, pch = 19, main = sprintf("r = %.2f", cor(x, y)))
abline(lm(y ~ x), col = "red")


plot_data <- tibble(
  x = x, y = y
) 




plot_data |> 
  ggplot(aes(x,y)) + 
  # geom_smooth(method = "lm", se = F, colour = "black", linetype = "dashed") +
  geom_point(alpha = 0) + 
  # geom_point(data = subplot_data, size = 3, pch = 21, colour = "#f77f00", fill = colorspace::lighten("#f77f00", 0.8), stroke = 1.5) +
  labs(
    y = "Psychological Variation",
    x = "Environmental Variation"
  ) +
  theme_minimal() + 
  theme(
    axis.text = element_blank(), 
    axis.title = element_text(size = 18)
  )

ggsave(filename = "correlation_example_blank.png", path = here("media", "figures"), width = 5, height = 5)


subplot_data <- plot_data |> slice_sample(n = 3)

subplot_data |> 
  ggplot(aes(x,y)) +
  geom_smooth(method = "lm", se = F, colour = "black", linetype = "dashed") +
  geom_point(size = 3, pch = 21, colour = "#f77f00", fill = colorspace::lighten("#f77f00", 0.8), stroke = 1.5) +
  geom_point(data = plot_data, alpha = 0) +
  labs(
    y = "Psychological Variation",
    x = "Environmental Variation"
  ) +
  theme_minimal() + 
  theme(
    axis.text = element_blank(), 
    axis.title = element_text(size = 18)
  )

ggsave(filename = "correlation_example_min2.png", path = here("media", "figures"), width = 5, height = 5)

plot_data |> 
  ggplot(aes(x,y)) + 
  geom_smooth(method = "lm", se = F, colour = "black", linetype = "dashed") +
  geom_point(size = 3, pch = 21, colour = "#f77f00", fill = colorspace::lighten("#f77f00", 0.8), stroke = 1.5) + 
  labs(
    y = "Psychological Variation",
    x = "Environmental Variation"
  ) +
  theme_minimal() + 
  theme(
    axis.text = element_blank(), 
    axis.title = element_text(size = 18)
  )

ggsave(filename = "correlation_example.png", path = here("media", "figures"), width = 5, height = 5)






