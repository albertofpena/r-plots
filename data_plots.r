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

  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]))) +
    labs(x = xname, y = yname) +
    geom_point(size = 1) +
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

violin_plot <- function(data, x, y, xname, yname, fit, color, colorname, title) {
  if (missing(colorname)) {
    colorname <- ""
  }

  if (missing(color)) {
    color <- "#ffffff"
  }

  if (missing(title)) {
    title <- ""
  }

  row <- grepl(x, rownames(summary(fit)$coefficients))
  row <- which(row == TRUE)

  beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
  p_value <- format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3)

  a <- ggplot(data = data,
              aes(x = unlist(data[, x]),
                  y = unlist(data[, y]),
                  fill = unlist(data[, color]))) +
    geom_violin(alpha = 0.5) +
    geom_boxplot(width = 0.1) +
    labs(title = title, x = xname, y = yname, fill = colorname) +
    theme_minimal() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(subtitle = paste0("\u03b2 = ", beta, ", ", "p = ", p_value))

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
    stat_cor(method = "pearson")
}

bland_altman_plot <- function(var1, var2, var1_name = "", var2_name = "",
                              title = "", sig_level = 0.95, ci_show = TRUE,
                              ci_color = "black", ci_fill = "grey", ci_alpha = 0.2) {

  average <- rowMeans(cbind(var1, var2))
  difference <- var1 - var2

  mean_diff <- mean(difference)

  # confidence interval
  lower_ci <- mean_diff - qnorm(1 - (1 - sig_level) / 2) * sd(difference)
  upper_ci <- mean_diff + qnorm(1 - (1 - sig_level) / 2) * sd(difference)

  # Bland-Altman plot
  ggplot(data = data.frame(average, difference), aes(x = average, y = difference)) +
    geom_point() +
    geom_hline(yintercept = mean_diff, linetype = "dashed") +
    geom_hline(yintercept = lower_ci, linetype = "dotted", color = ci_color) +
    geom_hline(yintercept = upper_ci, linetype = "dotted", color = ci_color) +
    geom_smooth(method = "lm", formula = "y~x", se = FALSE) +
    labs(title = title, x = "Average", y = "Difference") +
    theme_minimal() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5))
}

scatter_plot_fit_color <- function(data, y, x, color, yname, xname, fit, colorname) {
  if (missing(colorname)) {
    colorname <- ""
  }

  # Find string x in the rownames of the summary of the fit
  maineffect_x <- grepl(x, rownames(summary(fit)$coefficients))
  maineffect_x <- which(maineffect_x == TRUE)

  maineffect_color <- grepl(color, rownames(summary(fit)$coefficients))
  maineffect_color <- which(maineffect_color == TRUE)

  interaction_x_color <- grepl(paste0(x, ":", color), rownames(summary(fit)$coefficients))
  interaction_x_color <- which(interaction_x_color == TRUE)

  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]), color = unlist(data[, color]))) +
    labs(x = xname, y = yname, color = colorname) +
    geom_point(size = 1) +
    theme_classic() +
    geom_smooth(method = "lm", formula = "y ~ x", linewidth = 2) +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5)) +
    labs(subtitle = paste("Interaction effect: \u03b2 = ",
                  format(round(summary(fit)$coefficients[interaction_x_color, 1], 3), nsmall = 3),
                  ", p = ", format(round(summary(fit)$coefficients[interaction_x_color, 4], 3), nsmall = 3),
                  "\nMain effect of ", xname, ": \u03b2 = ",
                  format(round(summary(fit)$coefficients[maineffect_x, 1], 3), nsmall = 3),
                  ", p = ", format(round(summary(fit)$coefficients[maineffect_x, 4], 3), nsmall = 3),
                  "\nMain effect of ", colorname, ": \u03b2 = ",
                  format(round(summary(fit)$coefficients[maineffect_color, 1], 3), nsmall = 3),
                  ", p = ", format(round(summary(fit)$coefficients[maineffect_color, 4], 3), nsmall = 3)))
  return(a)
}
