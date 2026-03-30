varcor <- function(x, d = 5, a, b, ts, name) {
    plot.mat <- get_mfa_var(x)$cor[a:b, ]
    p <- min(plot.mat)
    q <- max(plot.mat)
    row.titles <- rownames(plot.mat)
    plot.mat <- plot.mat %>%
        as_tibble() |> 
        select(1:d) |> 
        pivot_longer(
            cols = colnames(plot.mat)[1:d], 
            names_to = "Dimension",    
            values_to = "Correlation"          
        ) |> 
        mutate(Variable = rep(row.titles, each = d)) |> 
        mutate(Variable = factor(Variable, levels = row.titles)) 
    ggplot(plot.mat, aes(y = Variable, x = Dimension, fill = Correlation)) + 
        geom_tile(color = "white", lwd = 5, linetype = 1) + coord_fixed() +
        scale_fill_gradient2(
                    low = "#FF0000",
                    mid = "#FFFFCC",
                    high = "#075AFF",
                    midpoint = 0,
                    limit = c(p, q)
                  ) +
        geom_text(aes(label = sprintf("%.2f", Correlation)), 
                    vjust = 0.6, 
                    fontface = "bold", 
                    color = "white", 
                    size = ts
                  ) +
        scale_x_discrete(position = "top") +
        scale_y_discrete(limits = rev) +
        theme_minimal() +
        theme(
            axis.title = element_blank(),
            text = element_text(size = 30, face = "bold"),
            legend.position = "right",
            legend.title = element_blank(),
            legend.key.height = unit(3, "cm"),  
        ) 
    ggsave(here("Plots", name), height = 20, width = 10)
}