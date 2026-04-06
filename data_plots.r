# Generate bullseye plots given the dataframe, x and y variables,
# fill variable, and title

library(ggplot2)
library(ggpubr)
library(car)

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

scatter_plot <- function(data, y, x, yname = "", xname = "") {
  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]))) +
    labs(x = xname, y = yname) +
    geom_point(size = 1) +
    theme_classic() +
    geom_smooth(method = "lm", formula = "y ~ x", linewidth = 2) +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5))
  return(a)
}

scatter_plot_fit <- function(data, y, x, yname, xname, fit) {

  is_permutation <- FALSE
  # check if fit is permutation test
  if (grepl("lmp", summary(fit)$call[1], fixed = TRUE)) {
    is_permutation <- TRUE
  }

  # Find string x in the rownames of the summary of the fit
  row <- grepl(x, rownames(summary(fit)$coefficients))
  row <- which(row == TRUE)

  beta <- ""
  p_value <- ""

  if (is_permutation) {
    beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
    p_value <- format(round(summary(fit)$coefficients[row, 3], 3), nsmall = 3)
  } else {
    beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
    p_value <- format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3)
  }

  a <- ggplot(data = data, aes(x = unlist(data[, x]), y = unlist(data[, y]))) +
    labs(x = xname, y = yname) +
    geom_point(size = 1) +
    theme_classic() +
    labs(subtitle = paste("\u03b2=", beta,
                  ", p=", p_value)) +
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

violin_plot <- function(data, x, y, xname, yname, fit, color, colorname, title, isanova = FALSE) {
  if (missing(colorname)) {
    colorname <- ""
  }

  if (missing(color)) {
    color <- "#ffffff"
  }

  if (missing(title)) {
    title <- ""
  }

  plot_coeff <- TRUE

  if (missing(fit) || typeof(fit) == "character") {
    plot_coeff <- FALSE
  }

  is_permutation <- FALSE
  # check if fit is permutation test
  if (!isanova && plot_coeff && grepl("lmp", summary(fit)$call[1], fixed = TRUE)) {
    is_permutation <- TRUE
  }

  p_value <- ""
  beta <- ""
  subtitle_text <- ""

  if (plot_coeff) {
    # Find string x in the rownames of the summary of the fit
    row <- grepl(x, rownames(summary(fit)$coefficients))
    row <- which(row == TRUE)

    if (isanova) {
      if (is_permutation) {
        subtitle_text <- ""
      } else {
        p_value <- format(car::Anova(fit, type = "II")$`Pr(>F)`[1], nsmall = 3, digits = 4, scientific = TRUE)
        subtitle_text <- paste("p ANOVA = ", p_value)
      }
    } else {
      if (is_permutation) {
        p_value <- format(round(summary(fit)$coefficients[row, 3], 3), nsmall = 3)
        beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
      } else {
        beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
        p_value <- format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3)
      }
      subtitle_text <- paste0("\u03b2 = ", beta, ", ", "p = ", p_value)
    }
  }

  a <- ggplot(data = data,
              aes(x = unlist(data[, x]),
                  y = unlist(data[, y]),
                  fill = unlist(data[, color]))) +
    geom_violin(alpha = 0.5) +
    geom_boxplot(width = 0.1) +
    labs(title = title, x = xname, y = yname, fill = colorname) +
    theme_minimal() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5))

  if (plot_coeff) {
    a <- a + labs(subtitle = subtitle_text)
  }

  return(a)
}

# Same as previous violin plot, but is a boxplot with jitter
boxplot_jitter <- function(data, x, y, xname, yname, fit, color, colorname, title, isanova = FALSE) {
  if (missing(colorname)) {
    colorname <- ""
  }

  if (missing(color)) {
    color <- "#ffffff"
  }

  if (missing(title)) {
    title <- ""
  }

  plot_coeff <- TRUE

  if (missing(fit) || typeof(fit) == "character") {
    plot_coeff <- FALSE
  }

  is_permutation <- FALSE
  # check if fit is permutation test
  if (!isanova && plot_coeff && grepl("lmp", summary(fit)$call[1], fixed = TRUE)) {
    is_permutation <- TRUE
  }

  p_value <- ""
  beta <- ""
  subtitle_text <- ""

  if (plot_coeff) {
    # Find string x in the rownames of the summary of the fit
    row <- grepl(x, rownames(summary(fit)$coefficients))
    row <- which(row == TRUE)

    if (isanova) {
      if (is_permutation) {
        subtitle_text <- ""
      } else {
        p_value <- format(anova(fit)$`Pr(>F)`[1], nsmall = 3, digits = 4, scientific = TRUE)
        subtitle_text <- paste("p ANOVA = ", p_value)
      }
    } else {
      if (is_permutation) {
        p_value <- format(round(summary(fit)$coefficients[row, 3], 3), nsmall = 3)
        beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
      } else {
        beta <- format(round(summary(fit)$coefficients[row, 1], 3), nsmall = 3)
        p_value <- format(round(summary(fit)$coefficients[row, 4], 3), nsmall = 3)
      }
      subtitle_text <- paste0("\u03b2 = ", beta, ", ", "p = ", p_value)
    }
  }

  a <- ggplot(data = data,
              aes(x = unlist(data[, x]),
                  y = unlist(data[, y]),
                  fill = unlist(data[, color]))) +
    geom_boxplot() +
    geom_jitter(color = "black", size = 0.8, alpha = 0.9, width = 0.2) +
    labs(title = title, x = xname, y = yname, fill = colorname) +
    theme_minimal() +
    theme(text = element_text(size = 10), title = element_text(size = 10, face = "bold"), axis.title = element_text(size = 10),
          plot.title = element_text(hjust = 0.5))

  if (plot_coeff) {
    a <- a + labs(subtitle = subtitle_text)
  }

  return(a)
}

# Add pearson's r to the correlation plot
correlation_plot <- function(data, x, y, xname, yname, title) {
  ggplot(data = data,
         aes(x = unlist(data[, x]),
             y = unlist(data[, y]))) +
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

# Calculate dataframes with FDR-corrected p-values in statistics with fs-ROIs
stats_fs_rois_grayvol <- function(df, var, test, covariates_model) {
  grayvol <- tibble()

  for (col in grep("lh_|rh_", names(df), value = TRUE)) {
    measure <- strsplit(col, "_")[[1]][3]
    label <- paste(strsplit(col, "_")[[1]][1], strsplit(col, "_")[[1]][2], sep = "_")

    if (grepl("grayvol", measure)) {

      if (test == "lm-x") {
        model_grayvol <- lm(paste0(col, " ~ ", var, " + ", covariates_model), data = df)
        p_value_grayvol <- summary(model_grayvol)$coefficients[2,4]
        stat_value_grayvol <- summary(model_grayvol)$coefficients[2,1]
      } else if (test == "lm-y") {
        model_grayvol <- lm(paste0(var, " ~ ", col, " + ", covariates_model), data = df)
        p_value_grayvol <- summary(model_grayvol)$coefficients[2, 4]
        stat_value_grayvol <- summary(model_grayvol)$coefficients[2, 1]
      } else if (test == "anova") {
        model_grayvol <- lm(paste0(col, " ~ ", var, " + ", covariates_model), data = df)
        p_value_grayvol <- anova(model_grayvol)$`Pr(>F)`[1]
        stat_value_grayvol <- anova(model_grayvol)$`F value`[1] }

      grayvol <- rbind(grayvol,
                       tibble(label = label,
                              measure = measure,
                              p_value = p_value_grayvol,
                              stat_value = stat_value_grayvol))
    }
  }
  grayvol <- grayvol %>% mutate(p_value_fdr = p.adjust(p_value, method = "fdr"))
  return(grayvol)
}

stats_fs_rois_thickavg <- function(df, var, test, covariates_model) {
  thickavg <- tibble()

  for (col in grep("lh_|rh_", names(df), value = TRUE)) {
    measure <- strsplit(col, "_")[[1]][3]
    label <- paste(strsplit(col, "_")[[1]][1], strsplit(col, "_")[[1]][2], sep = "_")

    if (grepl("thickavg", measure)) {

      if (test == "lm-x") {
        model_thickavg <- lm(paste0(col, " ~ ", var, " + ", covariates_model), data = df)
        p_value_thickavg <- summary(model_thickavg)$coefficients[2, 4]
        stat_value_thickavg <- summary(model_thickavg)$coefficients[2, 3]
      } else if (test == "lm-y") {
        model_thickavg <- lm(paste0(var, " ~ ", col, " + ", covariates_model), data = df)
        p_value_thickavg <- summary(model_thickavg)$coefficients[2, 4]
        stat_value_thickavg <- summary(model_thickavg)$coefficients[2, 3]
      } else if (test == "anova") {
        model_thickavg <- lm(paste0(col, " ~ ", var, " + ", covariates_model), data = df)
        p_value_thickavg <- anova(model_thickavg)$`Pr(>F)`[1]
        stat_value_thickavg <- anova(model_thickavg)$`F value`[1] }

      thickavg <- rbind(thickavg,
                       tibble(label = label,
                              measure = measure,
                              p_value = p_value_thickavg,
                              stat_value = stat_value_thickavg))
    }
  }
  thickavg <- thickavg %>% mutate(p_value_fdr = p.adjust(p_value, method = "fdr"))
  return(thickavg)
}

# Input as df the output dataframes from previous function stats_fs_rois 
brain_plot <- function(df, title, test) {
  a <- ggplot(df %>% filter(p_value_fdr < 0.05)) +
    geom_brain(atlas = dk,
               position = position_brain(hemi ~ side),
               aes(fill = stat_value)) +
    scale_fill_viridis_c(option = "cividis", direction = -1) +
    theme_void()

  if (test == "lm") {
    b <- a + labs(title = title,
                  subtitle = "Linear Model (FDR q < 0.05)",
                  fill = "\u03b2")
  } else if (test == "anova") {
    b <- a + labs(title = title,
                  subtitle = "ANOVA (FDR q < 0.05)",
                  fill = "f-value") }

  return(b)
}