library(dplyr)
library(ggplot2)
library(rlang)
library(patchwork)

pv <- read.csv("/Users/XXXXXX/CA_all_data.csv") 

pv <- pv %>%
  filter(suit_area != 0)

pv$white_rate <- pv$White/pv$Total_pop
pv$black_rate <- pv$Black/pv$Total_pop
pv$asian_rate <- pv$Asian/pv$Total_pop
pv <- pv %>% mutate(other_race = (Total_pop-White-Black-Asian)/Total_pop)
pv$hispanic_rate <- pv$Hispanic/pv$Total_pop
pv <- pv %>% mutate(senior = Age_65over/Total_pop)
pv <- pv %>% mutate(bachelor_rate = Bachelor/Pop_25over)
pv <- pv %>% mutate(unemployed_rate = Unemployed/Pop_16over)
pv <- pv %>% mutate(mhi_million = MHI/1000000)
pv <- pv %>% mutate(white_rate1 = white_rate*100)
pv <- pv %>% mutate(black_rate1 = black_rate*100)
pv <- pv %>% mutate(asian_rate1 = asian_rate*100)
pv <- pv %>% mutate(other_race1 = other_race*100)
pv <- pv %>% mutate(hispanic_rate1 = hispanic_rate*100)
pv <- pv %>% mutate(senior1 = senior*100)
pv <- pv %>% mutate(bachelor_rate1 = bachelor_rate*100)
pv <- pv %>% mutate(unemployed_rate1 = unemployed_rate*100)

pv <- pv %>% mutate(PV_Installation_Index = (pv_count*avg_size*6) / suit_area)

table(pv$PV_Installation_Index > 1)

pv <- pv %>%
  mutate(mismatch_group = case_when(
    PV_Installation_Index > 1 ~ "Over installation",
    PV_Installation_Index < 1 ~ "Under installation"
  ))

mean_by_group <- function(df, group_var, target_var) {
  group_var <- enquo(group_var)
  target_var <- enquo(target_var)
  
  df %>%
    filter(!is.na(!!group_var), !is.na(!!target_var)) %>%
    group_by(!!group_var) %>%
    summarise(mean = mean(!!target_var, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      !!quo_name(group_var) := factor(!!group_var, levels = c("Over installation", "Under installation"))
    )
}


fmt_4digit_strict <- function(x) {
  ax <- abs(x)
  
  out <- ifelse(
    is.na(x), NA_character_,
    ifelse(ax < 10,    sprintf("%.3f", x),
           ifelse(ax < 100,   sprintf("%.2f", x),
                  ifelse(ax < 1000,  sprintf("%.1f", x),
                         sprintf("%.0f", x))))
  )
  
  parts <- strsplit(out, "\\.")
  sapply(parts, function(p) {
    int_part <- p[1]
    dec_part <- ifelse(length(p) == 2, p[2], NA_character_)
    
    sign <- ifelse(substr(int_part, 1, 1) == "-", "-", "")
    int_abs <- sub("^-", "", int_part)
    
    int_comm <- format(
      as.numeric(int_abs),
      big.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
    
    if (!is.na(dec_part)) {
      paste0(sign, int_comm, ".", dec_part)
    } else {
      paste0(sign, int_comm)
    }
  })
}




plot_mean_bar_ttest <- function(df, group_var, target_var,
                                y_label = NULL, tag = NULL,
                                digits_bar = 3, digits_diff = 3,
                                y_breaks = NULL, y_labels = NULL,
                                sig_gap_ratio = 0.05,
                                group_levels = c("Over installation", "Under installation"),
                                group_labels = c("Over installation", "Under installation")) {
  
  group_var  <- enquo(group_var)
  target_var <- enquo(target_var)
  
  dat <- df %>% dplyr::filter(!is.na(!!group_var), !is.na(!!target_var))
  
  dat[[quo_name(group_var)]] <- factor(dat[[quo_name(group_var)]], levels = group_levels)
  
  sum_df <- mean_by_group(dat, !!group_var, !!target_var)
  
  mean_neg <- sum_df %>% dplyr::filter(!!group_var == group_levels[2]) %>% dplyr::pull(mean)
  mean_pos <- sum_df %>% dplyr::filter(!!group_var == group_levels[1]) %>% dplyr::pull(mean)
  
  diff_val   <- mean_pos - mean_neg
  diff_label <- fmt_4digit_strict(diff_val)
  
  t_res   <- t.test(dat[[quo_name(target_var)]] ~ dat[[quo_name(group_var)]])
  p_value <- t_res$p.value
  p_label <- ifelse(p_value < 0.001, "P < 0.001",
                    paste0("P = ", sprintf("%.3f", p_value)))
  
  label_text <- paste0(diff_label, " (", p_label, ")")
  
  if (is.null(y_label)) y_label <- quo_name(target_var)
  
  y_top_left  <- sum_df$mean[sum_df[[quo_name(group_var)]] == group_levels[1]]
  y_top_right <- sum_df$mean[sum_df[[quo_name(group_var)]] == group_levels[2]]
  
  gap <- max(sum_df$mean, na.rm = TRUE) * sig_gap_ratio
  
  y_v1 <- y_top_left  + gap
  y_v2 <- y_top_right + gap
  
  y_sig  <- max(y_v1, y_v2) + gap
  y_text <- y_sig + gap * 1.05

  p <- ggplot(sum_df, aes(x = !!group_var, y = mean, fill = !!group_var)) +
    geom_col(width = 0.6, color = "black") +
    
    scale_fill_manual(
      values = setNames(
        c("#4b8FC2", "#F28E2B"),
        group_levels
      )
    ) +
    
    
    labs(x = NULL, y = y_label, tag = tag) +

    scale_x_discrete(
      limits = group_levels,
      labels = setNames(group_labels, group_levels)
    ) +
    
    theme(legend.position = "none") +
    
    geom_segment(x = 1, xend = 2, y = y_sig, yend = y_sig, linewidth = 0.5) +
    geom_segment(x = 1, xend = 1, y = y_v1,  yend = y_sig, linewidth = 0.5) +
    geom_segment(x = 2, xend = 2, y = y_v2,  yend = y_sig, linewidth = 0.5) +
    annotate("text", x = 1.5, y = y_text, label = label_text, size = 3.5) +
    
    geom_text(
      aes(label = fmt_4digit_strict(mean), y = mean / 2),
      color = "white", size = 4, fontface = "bold"
    ) +
    
    
    theme(
      panel.background = element_blank(),
      panel.grid = element_blank(),
      axis.text.x  = element_text(size = 10, color = "black"),
      axis.text.y  = element_text(size = 10, color = "black"),
      axis.title.y = element_text(size = 10.5, color = "black"),
      axis.line.x.bottom = element_line(color = "black", linewidth = 0.5),
      axis.line.y.left   = element_line(color = "black", linewidth = 0.5),
      plot.tag = element_text(size = 15, face = "bold"),
      plot.tag.position = c(0.07, 1.05)
    ) +
    coord_cartesian(clip = "off")
  
  if (!is.null(y_breaks)) {
    upper_lim <- max(max(y_breaks), y_text, na.rm = TRUE) + gap * 0.8
    
    if (is.null(y_labels)) {
      y_labels <- function(x) ifelse(x == 0, "0", as.character(x))
    }
    
    p <- p + scale_y_continuous(
      breaks = y_breaks,
      labels = y_labels,
      limits = c(min(y_breaks), upper_lim),
      expand = c(0, 0)
    )
  } else {
 
    p <- p + scale_y_continuous(
      limits = c(0, max(y_text, max(sum_df$mean, na.rm = TRUE)) * 1.05),
      labels = function(x) ifelse(x == 0, "0", as.character(x)),
      expand = c(0, 0)
    )
  }
  
  return(p)
}



p1 <- plot_mean_bar_ttest(pv, mismatch_group, senior1,
                          y_label = "% Senior", tag = "a",
                          #digits_diff = 2,
                          y_breaks = c(0, 8, 16, 24))
p1


p2 <- plot_mean_bar_ttest(pv, mismatch_group, white_rate1,
                          y_label = "% White", tag = "b",
                          #digits_diff = 2,
                          y_breaks = c(0, 20, 40, 60))
p2


p3 <- plot_mean_bar_ttest(pv, mismatch_group, black_rate1,
                          y_label = "% Black", tag = "c",
                          y_breaks = c(0, 1.5, 3, 4.5))
p3


p4 <- plot_mean_bar_ttest(pv, mismatch_group, asian_rate1,
                          y_label = "% Asian", tag = "d",
                          #digits_bar = 2,
                          y_breaks = c(0, 4, 8, 12))
p4

p5 <- plot_mean_bar_ttest(pv, mismatch_group, other_race1,
                          y_label = "% Other Race", tag = "e",
                          y_breaks = c(0, 14, 28, 42))
p5

p6 <- plot_mean_bar_ttest(pv, mismatch_group, hispanic_rate1,
                          y_label = "% Hispanic", tag = "f",
                          #digits_diff = 2,
                          y_breaks = c(0, 12, 24, 36))
p6

p7 <- plot_mean_bar_ttest(pv, mismatch_group, bachelor_rate1,
                           y_label = "% Bachelor", tag = "g",
                           #digits_diff = 2,
                           y_breaks = c(0, 12, 24, 36))
p7

p8 <- plot_mean_bar_ttest(pv, mismatch_group, unemployed_rate1,
                           y_label = "% Unemployed", tag = "h",
                           #digits_diff = 2,
                           y_breaks = c(0, 1.5, 3, 4.5))
p8


p9 <- plot_mean_bar_ttest(pv, mismatch_group, mhi_million,
                           y_label = "Median Income (million $)", tag = "i",
                           y_breaks = c(0, 0.04, 0.08, 0.12),
                           #digits_diff = 3,
                           y_labels = scales::comma)
p9



aligned <- align_patches(p1, p2, p3, p4, p5, p6, p7, p8, p9)

top_row <- wrap_elements(aligned[[1]]) + 
  wrap_elements(aligned[[2]]) + 
  wrap_elements(aligned[[3]]) 
plot_layout(nrow = 1)

bottom_row1 <- wrap_elements(aligned[[4]]) + 
  wrap_elements(aligned[[5]]) + 
  wrap_elements(aligned[[6]]) 
plot_layout(nrow = 1)

bottom_row2 <- wrap_elements(aligned[[7]]) + 
  wrap_elements(aligned[[8]]) + 
  wrap_elements(aligned[[9]])
plot_layout(nrow = 1)

figure3 <- top_row / bottom_row1 / bottom_row2 + plot_layout(heights = c(1, 1, 1))

figure3

