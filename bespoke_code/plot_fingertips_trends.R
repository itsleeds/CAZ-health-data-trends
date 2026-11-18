library(hrbrthemes)

# This runs after running some of the code in the fingertips trends qmd file

# Display labels for CAZ names (e.g. "BANES" shown as "B&NES"); CAZLabel is
# created in fingertips_trends.qmd, this keeps the script working if it is missing
source(file.path(here::here(), "caz_labels.R"))
df_plot_asthma <- df_plot_asthma |>
  mutate(CAZLabel = caz_label(CAZName))

up_asthma <- df_plot_asthma |>
  filter(str_detect(TimeperiodSortable,"2024",negate = TRUE)) |> 
  ggplot(aes(x = TimeperiodSortable, y = Value, col = CAZLabel)) +
  geom_line(
    data = admissions_control |> filter(IndicatorID == 90810)|>
      filter(str_detect(TimeperiodSortable,"2024",negate = TRUE)),
    aes(
      linetype = "National Control"
      ),
    col = "grey10"
  ) +
  geom_line(alpha = 0.8) +
  scale_x_continuous(
    breaks = breaks_asthma,
    labels = \(x) timeperiod_labels[as.character(x)]
  ) +
  facet_grid(Age ~ .) +
  # theme_light() +
  scale_color_discrete(type = "qual", palette = "Dark2") +
  scale_linetype_manual(values = "dashed") +
  guides(color = guide_legend(ncol = 1))+
  theme_ipsum_inter(base_size = 8, plot_title_size = 12,strip_text_size = 10)+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        legend.position = "right",
        legend.key.spacing = unit(0, 'mm'),
        legend.title.position = "top",legend.byrow = T,
        # strip.background = element_rect(fill = "gray10"),
        panel.spacing=unit(1, "lines"),panel.grid.minor = element_blank()
        ) +
  labs(
    title = "Hospital Admissions for Asthma (under 19 years)",
    y = "per 100,000",
    col = "Area",
    linetype = NULL,
    x = NULL
  )



up_asthma

ggsave(filename = "trend_fingertips_asthma_admisions_und19.png",
       plot = up_asthma,
       dpi = 330,units = "cm",width = 18,height = 13)

