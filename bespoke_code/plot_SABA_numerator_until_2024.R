# This runs after running some of the code in the CAZ prescription trends qmd file
#
# Produces a single faceted figure (one panel per CAZ, shared legend) sized to
# fill an A4 page, showing SABA prescriptions per patient up to 2024.

# Display labels for CAZ names (e.g. "BANES" shown as "B&NES")
source(file.path(here(), "caz_labels.R"))

location_levels <- c("within CAZ", "within 1km", "within 5km", "out CAZ", "Control")

# Monthly SABA prescriptions aggregated by CAZ and location class
SABA_numerator_bespoke <- CAZ_SABA |>
  left_join(
    CAZ_practices |>
      st_drop_geometry() |>
      select(code, location_class, CAZ_name),
    by = c("org_id" = "code")
  ) |>
  summarise(
    across(c(NUMBER_OF_PATIENTS, numerator, denominator), \(x) {
      sum(x, na.rm = T)
    }),
    .by = c(location_class, CAZ_name, month, year, date)
  ) |>
  mutate(calc_value = numerator / denominator) |>
  filter(year <= 2024) |>
  left_join(CAZ_lst |> select(CAZ, Start), by = c("CAZ_name" = "CAZ"))

# Raw monthly series (faint lines)
raw_data <- SABA_numerator_bespoke |>
  mutate(
    CAZ_label = caz_label(CAZ_name),
    location_class = factor(location_class, levels = location_levels)
  )

# Data for the linear trends: each CAZ from its start year to 2024, plus the
# national control over the same period
trend_data <- SABA_numerator_bespoke |>
  distinct(CAZ_name, Start) |>
  mutate(
    data = map2(CAZ_name, Start, \(caz, start) {
      SABA_numerator_bespoke |>
        filter(CAZ_name == caz) |>
        select(-CAZ_name, -Start) |>
        bind_rows(noCAZ_SABA_aggre) |>
        filter(between(year, start, 2024))
    })
  ) |>
  unnest(data) |>
  mutate(
    CAZ_label = caz_label(CAZ_name),
    location_class = factor(location_class, levels = location_levels)
  )

plot_SABA_numerator_bespoke <- raw_data |>
  ggplot(aes(
    x = date,
    y = numerator / NUMBER_OF_PATIENTS,
    colour = location_class
  )) +
  geom_line(aes(group = location_class), alpha = 0.2, linewidth = 0.2) +
  geom_smooth(
    data = trend_data,
    method = "lm",
    formula = 'y ~ x',
    se = F,
    linewidth = 0.6,
    aes(linetype = location_class)
  ) +
  facet_wrap(~CAZ_label, ncol = 2) +
  # Start the axis on 1 January so the first year (2020) gets a labelled break
  scale_x_date(
    limits = c(
      floor_date(min(raw_data$date), "year"),
      as.Date("2025-01-01")
    ),
    date_breaks = "1 year",
    date_labels = "%Y",
    expand = expansion(mult = 0.01)
  ) +
  scale_y_continuous(limits = c(0, 0.06)) +
  scale_colour_manual(
    values = c(cols4all::c4a(palette = "set1")[1:4], "gray30"),
    drop = FALSE
  ) +
  scale_linetype_manual(
    values = c(rep("solid", 4), "dashed"),
    drop = FALSE
  ) +
  theme_minimal(base_size = 9) +
  theme(
    # 7 CAZs in a 2-column grid leave the bottom-right slot empty: use it for
    # the shared legend
    legend.position = "inside",
    legend.position.inside = c(0.75, 0.12),
    legend.title = element_text(face = "bold"),
    legend.key.width = unit(10, "mm"),
    strip.text = element_text(face = "bold", size = 9),
    panel.spacing = unit(0.8, "lines"),
    # extra right margin so the last year label is not clipped
    plot.margin = margin(t = 2, r = 5, b = 2, l = 2, unit = "mm"),
    panel.grid.minor = element_blank()
  ) +
  guides(
    colour = guide_legend(ncol = 1),
    linetype = guide_legend(ncol = 1)
  ) +
  labs(
    y = "Prescriptions of SABA inhalers per patient",
    colour = "Location Class",
    linetype = "Location Class",
    x = NULL
  )

# A4 portrait (210 x 297 mm) with ~25 mm side margins, ~35 mm top/bottom
# margins and ~20 mm reserved for the figure caption
ggsave(
  plot = plot_SABA_numerator_bespoke,
  units = "mm",
  width = 160,
  height = 205,
  dpi = 330,
  bg = "white",
  create.dir = TRUE,
  filename = file.path(
    here(),
    "bespoke_code/figures",
    "trend_all_CAZ_SABA_numerator.png"
  )
)
