# Packages -------------------------------------------------------------------------

library(tidyverse)
library(marquee)

# Data -----------------------------------------------------------------------------

tt <- tidytuesdayR::tt_load(2026, 50)
poty <- tt$clean_table

poties <-
  poty |>
  dplyr::mutate(
    .by = name,
    n = dplyr::n(),
  ) |>
  dplyr::filter(n > 1) |>
  dplyr::pull(name)

poty_clean <-
  poty |>
  dplyr::filter_out(stringr::str_detect(gender, "Group")) |>
  tidyr::separate_wider_delim(
    lifetime,
    "–",
    names = c("birth_year", "death_year"),
    too_few = "align_start",
    too_many = "merge"
  ) |>
  dplyr::mutate(
    birth_year = stringr::str_remove_all(birth_year, "Born ") |>
      as.double(),
    death_year_clean = death_year |>
      as.double() |>
      tidyr::replace_na(2026),
    labs = dplyr::if_else(name %in% poties, glue::glue("{{.hg {name}}}"), name)
  )

# Helper func ----------------------------------------------------------------------

source("cap_func.R")

# Misc -----------------------------------------------------------------------------

# Fonts
systemfonts::require_font("Atkinson Hyperlegible Next")
systemfonts::require_font("Literata")

# Colors
col_red <- "#5c0536"
col_paper <- "#f4f2ec"
col_ink <- "#201b20"
col_muted <- "#7b6fa0"
col_brown <- "#a8516e"

# y-axis style
axis_style <-
  marquee::classic_style(11, weight = "thin") |>
  marquee::modify_style(
    "hg",
    size = marquee::relative(1.05),
    color = col_red,
    weight = "ultrabold",
    baseline = 1
  )

# Texts
caption_text <-
  generate_caption(
    "Time Person of the Year. (2026, December 10). In Wikipedia. https://en.wikipedia.org/wiki/Time_Person_of_the_Year",
    50
  ) |>
  stringr::str_replace_all("<br>", "\\\\\n")

title_text <- "**Few people have been Time's Person of the Year more than once, mostly U.S. presidents**"

subtitle_text <- "{.hg Stars \u2605} mark the {.hg years each person received the title} and {.hg horizontal bars} show their {.hg lifespan}. **Solid bar** means the person is still **alive**."

alt_text <- "Timeline chart of Time magazine's Person of the Year winners from 1927 to 2026, with stars marking award years, bars showing each person's lifespan and multiple-time winners are highlighted. Few have won more than once: 10 of the 15 reapeat winners are U.S. presidents, and only Franklin D. Roosevelt has won three times."

# other
star_size <- 4
# Plot -----------------------------------------------------------------------------

p <-
  poty_clean |>
  ggplot2::ggplot(ggplot2::aes(
    birth_year,
    reorder(labs, year, decreasing = TRUE)
  )) +
  ggplot2::geom_linerange(
    ggplot2::aes(
      xmin = birth_year,
      xmax = death_year_clean,
      color = dplyr::if_else(name %in% poties, col_brown, col_muted),
      linewidth = dplyr::if_else(name %in% poties, 1.1, 0.618),
      linetype = dplyr::if_else(is.na(death_year), "solid", "21")
    ),
    alpha = 0.6,
    show.legend = FALSE
  ) +
  marquee::geom_marquee(
    ggplot2::aes(
      x = year,
      label = "\u2605",
      size = dplyr::if_else(name %in% poties, star_size, star_size * 0.618),
      color = dplyr::if_else(name %in% poties, col_red, col_muted)
    ),
    style = marquee::classic_style(baseline = 1),
    show.legend = FALSE
  ) +
  ggplot2::scale_color_identity() +
  ggplot2::scale_size_identity() +
  ggplot2::scale_linewidth_identity() +
  ggplot2::scale_linetype_identity() +
  ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = c(2, 0))) +
  ggplot2::labs(
    title = title_text,
    subtitle = subtitle_text,
    caption = caption_text,
    alt = alt_text
  ) +
  ggplot2::theme_classic(
    base_family = "Atkinson Hyperlegible Next",
    paper = col_paper,
    ink = col_ink
  ) +
  ggplot2::theme_sub_axis_y(
    text = marquee::element_marquee(style = axis_style, color = col_muted)
  ) +
  ggplot2::theme_sub_axis(
    title = ggplot2::element_blank(),
    ticks = ggplot2::element_line(linewidth = 0.31),
    ticks.length = ggplot2::unit(1.6, "mm")
  ) +
  ggplot2::theme_sub_axis_x(text = element_marquee(size = ggplot2::rel(1))) +
  ggplot2::theme_sub_plot(
    title.position = "plot",
    title = marquee::element_marquee(
      family = "Literata",
      width = 0.96,
      size = ggplot2::rel(1.6)
    ),
    caption.position = "plot",
    caption = marquee::element_marquee(
      width = 0.96,
      size = ggplot2::rel(0.8),
      color = colorspace::lighten(col_ink, 0.3)
    ),
    subtitle = marquee::element_marquee(
      width = 0.95,
      family = "Atkinson Hyperlegible Next",
      style = marquee::classic_style() |>
        marquee::modify_style(
          "hg",
          color = col_red,
          weight = "bold"
        )
    ),
    margin = ggplot2::margin(10, 20, 5, 20)
  ) +
  ggplot2::coord_cartesian(clip = "off")


ggh4x::save_plot(
  plot = p,
  here::here("2026/w50", "2026_w50-time_poty.png"),
  width = 20.32,
  height = 25.4,
  units = "cm",
  dpi = 600
)
