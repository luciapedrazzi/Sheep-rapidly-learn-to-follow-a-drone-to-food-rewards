####### FIGURE 2 & DESCRIPTIVE STATS ----

# 1. Load libraries ----

library(tidyverse)   
library(ggpattern)   
library(ggnewscale)  
library(cowplot)     
library(scales)

theme_set(theme_cowplot()) #theme for plots

# 2. Flock engagement and success (figure 2A)----

# upload "df_flock.csv"

#df_flock <- read.csv("Your Path/df_flock.csv")

## 2.1. Descriptive stats ----

# arrival_drone and decision_flock are in UTC and 1 min 58 sec before start_ and stop_trial to match GPS data
# start_ and stop_ trial are is BST
# first_ , fifty_ and last_sheep are merely the amount of time after the arrival of the drone

df_flock <- df_flock |>
  group_by(phase) |>
  mutate(
    date = as.Date(date),
    median_perc = median(perc[perc != 0], na.rm = T),
    median_lag1 = median(lag1[perc != 0], na.rm = T),
    median_lag2 = median(lag2[perc != 0], na.rm = T),
    mean_perc = mean(perc[perc != 0], na.rm = T),
    mean_lag1 = mean(lag1[perc != 0], na.rm = T),
    mean_lag2 = mean(lag2[perc != 0], na.rm = T)
  ) |> ungroup() |>
  arrange(date)

## 2.2. Figure 2A ----

phase_colors <- c(
  "Drone-food association"    = "#009E73", 
  "Binary choice"   = "#56B4E9", 
  "Two-step choice"   = "#D55E00", 
  "Guide to pen"   = "#CC79A7"
)

(figure2A <- ggplot(df_flock |> arrange(boutdrone) |> distinct(date, .keep_all = T), aes(x = factor(date), y = perc, fill=phase, color=phase)) +
    geom_col(width=0.5) +
    labs(
      x = "Day (July)",
      y = "Flock engagement (%)"
    ) +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%d"))+
    scale_y_continuous(
      breaks = seq(0, 100, 25), limits = c(0, 100),
      name = "Flock engagement (%)",
      sec.axis = sec_axis(transform = ~ . / 100, name = "Accuracy", breaks = c(0, 0.5, 1))) +
    scale_fill_manual(values = phase_colors) +
    scale_color_manual(values = phase_colors) +
    geom_point(inherit.aes=F, aes(x=factor(date), y=acc), size = 1.5, color="#333333") +
    geom_line(inherit.aes = FALSE, aes(x = factor(date), y = acc, group = 1), 
              color = "#333333",
              linewidth = 0.7)+
    theme_cowplot(font_size=18, rel_small=0.8)  +
    theme(legend.position="none", axis.title.y.right = element_text(angle = 90)) 
    
) 

# 3. Latencies (figure 2B) ----

# upload "df_flock.csv"

df_lat <- df_flock |>
  pivot_longer(
    cols = c(lag1, lag2),
    names_to = "type_l",
    values_to = "lat_all"
  ) |>
  filter(!(boutdrone %in% c(12,14) & type_l %in% c("lag2"))) |>
  mutate(
    day = as.numeric(day(date))
  )
  
start <- as.Date("2024-07-01")
end <- as.Date("2024-07-22")
bpd <- data.frame(date = seq(from = start, to = end, by = "day"))

bpd1 <- bpd |>
  filter(!(date %in% as.Date(c("2024-07-16", "2024-07-18", "2024-07-20", "2024-07-21")))) |>
  mutate(
    phase = case_when(
      date <= as.Date("2024-07-04") ~ "Drone-food association",
      date >= as.Date("2024-07-05") & date <= as.Date("2024-07-12") ~ "Binary choice",
      date >= as.Date("2024-07-13") & date <= as.Date("2024-07-17") ~ "Two-step choice",
      date %in% as.Date(c("2024-07-19", "2024-07-22")) ~ "Guide to pen",
      TRUE ~ NA_character_
    )
  ) |> group_by (phase) |>
  mutate(
    start = min(date),
    end = max(date),
    start2 = as.numeric(day(min(date))),
    end2 = as.numeric(day(max(date)))
  ) |> ungroup()

squish_trans <- trans_new( #to introduce a break in the y axis
  name = "squish",
  transform = function(x) {
    # 0 to 350 takes up 90% of the visual space (0 to 0.9)
    # 350 to 850 takes up remaining 10% (0.9 to 1.0)
    ifelse(x <= 350, 
           (x / 350) * 0.9, 
           0.9 + ((x - 350) / (850 - 350)) * 0.1)
  },
  inverse = function(x) {
    # Inverse logic: split visual space at 0.9
    ifelse(x <= 0.9, 
           (x / 0.9) * 350, 
           350 + ((x - 0.9) / 0.1) * (850 - 350))
  }
)

(figure2B <- ggplot(df_lat |> arrange(boutdrone), 
                   aes(x = as.factor(day), y = lat_all, 
                       fill = type_l, 
                       pattern = type_l, 
                       group = boutdrone)) +
  geom_col_pattern(
    position = position_dodge2(padding = 0.3,preserve = "single"),
    color="black",
    linewidth = 0.5,
    pattern_color = "white",      
    pattern_fill = "white",       
    pattern_angle = 45,          
    pattern_density = 0.1,       
    pattern_spacing = 0.025,
    pattern_size = 0.1      
  ) +
  labs(x = "Day (July)", y = "Latency (s)") +
  scale_fill_manual(values = c(lag1 = "#4A555E", lag2="#D1D5D8"), guide = "none") +
  scale_pattern_manual(values = c(lag1 = "stripe", lag2 = "none"), guide = "none") +
  scale_x_discrete(labels = function(x) sprintf("%02d", as.numeric(x))) +
  scale_y_continuous(
    trans = squish_trans, 
    limits = c(0, 1150),
    breaks = c(0, 100, 200, 300, 850)
  ) +
  coord_cartesian(clip = "off") +
  annotate("segment", x = -Inf, xend = -Inf, y = 0, yend = 340, color = "black", linewidth = 0.5) +
  annotate("segment", x = -Inf, xend = -Inf, y = 460, yend = 1150, color = "black", linewidth = 0.5) +
  annotate("text", x = -Inf, y = 350, label = "//", size = 5, hjust = 0.5, angle = -20) +
  new_scale_fill() +
  geom_rect(data = bpd1,
            aes(xmin = as.factor(start2), xmax = as.factor(end2), 
                ymin = 1000, ymax = 1150, fill = phase),
            inherit.aes = FALSE) +
  scale_fill_manual(values = phase_colors) +
  theme_cowplot(font_size = 18, rel_small = 0.8) +
  theme(
    legend.position = "none",
    axis.line.y = element_blank() 
  )
)

# 4. Individual participation (figure 2C) ----

#upload "df_ind.csv"

#df_ind <- read.csv("Your Path/df_ind.csv")

(figure2C <- ggplot(df_ind, aes(x = reorder(TagID, -order), y = perc, 
                               fill = perc_type, 
                               pattern = perc_type)) +
  geom_col_pattern(
    position = position_dodge2(padding = 0.3, preserve = "single"),
    color = "black",
    pattern_fill = "white",  
    pattern_color = "white", 
    pattern_angle = 45,           
    pattern_density = 0.05,       
    pattern_spacing = 0.05      
  ) +
  labs(x = "Sheep ID", y = "Individual feeding frequency (%)") +
  scale_fill_manual(values = c(b_init="#D1D5D8", a_part="#4A555E")) + 
  scale_pattern_manual(values = c(b_init = "none", a_part = "stripe")) +
  scale_y_continuous(
    name = "Individual engagement (%)",
    sec.axis = sec_axis(transform = ~ ., name = "Individual leadership (%)")
  ) +
  theme_cowplot(font_size = 18, rel_small = 0.8) +
  theme(
    legend.position = "none", 
    axis.title.y.right = element_text(angle = 90)
  )
)

# 5. Combined and save ----
comb_succA <- plot_grid(
  figure2A,
  figure2B,
  ncol = 2,
  labels=c("(A)", "(B)"),
  label_x = -0.01
)

(comb_succB <- plot_grid(figure2C,
                         ncol = 1,
                         labels=c("(C)"),
                         label_y = 1.03,
                         label_x = -0.005
))

comb_succ <- plot_grid(
  comb_succA, comb_succB,
  ncol = 1
)

#save the figures with ggsave

ggsave(filename = file.path(pdir, "Figure_2.pdf"), comb_succ, 
       width = 14, height = 8, dpi = 600, limitsize = FALSE, bg="white")
