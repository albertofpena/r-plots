# Generate bullseye plots given the dataframe, x and y variables,
# fill variable, and title

library(ggplot2)
library(ggpubr)

bullseye_plot <- function(df, x, y, fill,
                          title, palette,
                          fill_limits,
                          fill_direction,
                          bar_title) {
  if (missing(title)) {
    title <- ""
  }

  if (missing(palette)) {
    palette <- "Reds"
  }

  if (missing(fill_limits)) {
    fill_limits <- c()
  }

  if (missing(fill_direction)) {
    fill_direction <- -1
  }

  if (missing(bar_title)) {
    bar_title <- ""
  }

  ggplot(df, aes(x = as.factor({{ x }}),
                 y = {{ y }},
                 fill = {{ fill }})) +
    geom_bar(stat = "identity") +
    geom_col(width = 1, color = "black") +
    theme(legend.position = "top") +
    scale_fill_distiller(direction = {{ fill_direction }},
                         palette = {{ palette }},
                         limits = {{ fill_limits }},
                         name = {{ bar_title }}) +
    scale_y_continuous(limits = c(-1, 4.3)) +
    coord_polar() +
    ggtitle(title) +
    theme_classic() +
    theme(axis.ticks = element_blank(),
          panel.grid = element_blank(),
          axis.line = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.text.y = element_blank(),
          axis.text.x = element_text(size = 14, face = "bold"),
          plot.title = element_text(face = "bold", hjust = 0.5))
}

scatter_plot_fit <- function(data, y, x, yname, xname, fit) {
  # Find string x in the rownames of the summary of the fit
  row <- grepl(x, rownames(summary(fit)$coefficients))
  row <- which(row == TRUE)

  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]))) + labs(x = xname, y = yname) +  geom_point(size = 1) +
    theme_classic() +
    ggtitle(paste("\u03b2=",
                  format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3),
                  ", p=", format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3))) +
    geom_smooth(method = "lm", formula = "y ~ x", linewidth = 2) +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5))
  return(a)
}

plot_sex <- function(data, x, y, yname, fit) {
  # Find string x in the rownames of the summary of the fit
  row <- grepl(x, rownames(summary(fit)$coefficients))
  row <- which(row == TRUE)

  beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
  p_value <- format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3)

  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]))) +
    labs(x = "Sex", y = yname) +
    geom_boxplot() +
    theme_classic() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    ggtitle(paste("\u03b2 = ", beta, ", ", "p = ", p_value))

  return(a)
}

# Add pearson's r to the correlation plot
correlation_plot <- function(data, x, y, xname, yname, title) {
  ggplot(data = data,
         aes(x = x,
             y = y)) +
    geom_point() +
    geom_smooth(method = "lm", formula = "y~x") +
    labs(title = title, x = xname, y = yname) +
    theme_minimal() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    stat_cor(method = "pearson", label.x = 0.5, label.y = 0.9)
}