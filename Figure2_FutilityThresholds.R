library(ggplot2)
library(ggpubr)

p0 <- ggplot(data = data.frame(x = c(-4, 4)), aes(x)) +
  stat_function(fun = dnorm, n = 101, args = list(mean = 0, sd = 1)) + ylab("") +
  scale_y_continuous(breaks = NULL) +
  xlab(element_blank()) +
  scale_x_continuous(limits = c(-3.5, 3.5)) +
  stat_function(fun = dnorm, 
                xlim = c(2.178081,4),
                geom = "area", fill="green", alpha=.5) +
  stat_function(fun = dnorm, 
                xlim = c(-4, 2.178081),
                geom = "area", fill="blue", alpha=.5) +
  annotate("text", x=-.1, y=.13, label="Collect Remaining 50%") +
  annotate("text", x=2.9, y=.13, label="Reject H0") +
  theme_minimal()

p1 <- ggplot(data = data.frame(x = c(-4, 4)), aes(x)) +
  stat_function(fun = dnorm, n = 101, args = list(mean = 0, sd = 1)) + ylab("") +
  scale_y_continuous(breaks = NULL) +
  xlab(element_blank()) +
  scale_x_continuous(limits = c(-3.5, 3.5)) +
  stat_function(fun = dnorm, 
                xlim = c(-4,-1),
                geom = "area", fill="red", alpha=.5) +
  stat_function(fun = dnorm, 
                xlim = c(2.178081,4),
                geom = "area", fill="green", alpha=.5) +
  stat_function(fun = dnorm, 
                xlim = c(-1, 2.178081),
                geom = "area", fill="blue", alpha=.5) +
  annotate("text", x=-2.2, y=.13, label="Stop for Futility") +
  annotate("text", x=.3, y=.13, label="Collect Remaining 50%") +
  annotate("text", x=2.9, y=.13, label="Reject H0") +
  theme_minimal()

p2 <- ggplot(data = data.frame(x = c(-4, 4)), aes(x)) +
  stat_function(fun = dnorm, n = 101, args = list(mean = 0, sd = 1)) + ylab("") +
  scale_y_continuous(breaks = NULL) +
  scale_x_continuous(limits = c(-3.5, 3.5)) +
  xlab("t-value at Interim Analysis") +
  stat_function(fun = dnorm, 
                xlim = c(-4,0),
                geom = "area", fill="red", alpha=.5) +
  stat_function(fun = dnorm, 
                xlim = c(2.178081,4),
                geom = "area", fill="green", alpha=.5) +
  stat_function(fun = dnorm, 
                xlim = c(0, 2.178081),
                geom = "area", fill="blue", alpha=.5) +
  annotate("text", x=-.9, y=.07, label="Stop for Futility") +
  annotate("text", x=.9, y=.07, label="Collect Remaining 50%") +
  annotate("text", x=2.9, y=.07, label="Reject H0") +
  theme_minimal()




figure <- ggarrange(p0 + rremove("x.text"), p1 + rremove("x.text"), p2, 
          labels = c("No Futility Threshold", "Low Futility Threshold", "High Futility Threshold"),
          ncol = 1, nrow = 3)
figure
ggsave(plot=figure, filename="Figures/Figure2.png", width=10, height=6.38, dpi=400)

  
