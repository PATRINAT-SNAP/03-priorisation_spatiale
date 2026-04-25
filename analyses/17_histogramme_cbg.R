font_size <- 15
Colgrad <- c("white","lightblue", "purple")
my_colrs <- colorRampPalette(
  Colgrad
)(
  max(i$CBG, na.rm = T) + 1
)[
  (mo$CBG |> as.data.table() |> unlist(use.names = F)) + 1
]

all_cbg <- (mo$CBG |> as.data.table() |> unlist(use.names = F))
max_cbg <- max(all_cbg, na.rm = T)

# hi <- hist(
#   all_cbg, 
#   plot = F, 
#   seq(0, max_cbg, max_cbg/20)
# )
# hist(
#   all_cbg, 
#   seq(0, max_cbg, max_cbg/20), 
#   xlim   = c(0, max_cbg), 
#   main   = NA, 
#   xlab   = "Contribution par maille (CBG)", ylab = "Fréquence", 
#   col    = colorRampPalette(Colgrad)(length(hi$counts)), 
#   border = colorRampPalette(Colgrad)(length(hi$counts)), 
#   cex    = 1, 
#   xaxt   = "n", 
#   20
# )
# axis(1, tick =F)


s <- seq(0, max_cbg, max_cbg/20)

o     <- cut(all_cbg, breaks = s, labels = s[-1], include.lowest = F) |> 
  table()
n_max <- o[which(o %in% max(o))] |> as.numeric()

O <- table(all_cbg == 0)[c("TRUE")]
names(O) <- 0

o <- c(O, o)

v <- rep("", length(o))
v[1] <- o[1]
v[length(v)] <- o[length(o)]

o <- tibble(
  value = names(o) |> as.numeric(), 
  count = as.numeric(o),
  label = v
)

# n_10  <- 10 ** floor(log(n_max)/log(10))
# o$count[1] <- ifelse(
#   o$count[1] > 2 * n_max, round(2 * n_max / n_10, 0) * n_10, o$count[1]
# )
o$count[1] <- ifelse(o$count[1] > n_max, n_max, o$count[1])

p_hist <- ggplot(data = o, aes(x = value, y = count)) + 
  geom_col(aes(fill = value), width = 5, col = "black") + 
  geom_text(aes(label = label), vjust = - .5, size = 4, family = "Arial") + 
  scale_fill_gradient2(
    low       = "white",
    mid       = "lightblue",
    high      = "purple",
    midpoint  = max(all_cbg, na.rm = T)/2,
    na.value  = "transparent",
    guide     = guide_colorbar(
      title = "CBG",
      theme = theme(
        legend.title = element_text(family = "Arial", size = 15),
        legend.text  = element_text(family = "Arial", size = 15),
        legend.key.height = unit(5, "cm")
      )
    )
  ) + 
  xlab("Contribution par mailleb (CBG)") + 
  ylab("Fréquence") + 
  scale_x_continuous(expand = c(0.01, 0)) + 
  scale_y_continuous(expand = c(0, 0)) +
  theme(
    axis.text           = element_text(family = "Arial", size = font_size), 
    axis.title          = element_text(family = "Arial", size = font_size), 
    panel.background    = element_blank(), 
    axis.line.y         = element_line(),
    axis.ticks.x        = element_blank(),
    axis.text.x         = element_text(vjust = -1),
    axis.title.x        = element_text(vjust = -.25),
    axis.text.y         = element_text(hjust = 1),
    axis.title.y        = element_text(vjust = 1.5),
    axis.ticks.length.y = unit(0.3, "in"),
    legend.position     = "none", 
    plot.background     = element_rect(colour = "black")
  )
# p_hist