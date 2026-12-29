# Packages -------------------------------------------------------------------------

library(tidyverse)
library(marimekko)
library(marquee)

# Helper func ----------------------------------------------------------------------

source("cap_func.R")

# Data -----------------------------------------------------------------------------

tt <- tidytuesdayR::tt_load(2026, 52)
oecd <- tt$oecd

plot_data <-
  oecd |>
  dplyr::summarize(
    .by = c(oa_status, oecd_major),
    n_dois = sum(n_dois),
  ) |>
  dplyr::mutate(
    .by = oecd_major,
    prop = n_dois / sum(n_dois) * 100,
    oecd_major = stringr::str_to_sentence(oecd_major) |>
      stringr::str_wrap(16),
    oa_status = stringr::word(oa_status) |>
      stringr::str_to_title()
  )

# Misc -----------------------------------------------------------------------------

col_paper <- "#fafaf8"
col_ink <- "#1a1a1a"
col_diamond <- "#04A3BD"
col_gold <- "#F0BE3D"
col_hybrid <- "#931E18"

caption_text <- generate_caption(
  "Butler, L.-A. et al. (2022). Annual article processing charges (APCs) and number of gold and hybrid open access articles in Web of Science-indexed journals published by Elsevier, Sage, Springer-Nature, Taylor & Francis and Wiley 2015-2018. Dataset. https://doi.org/10.5281/zenodo.7086420",
  52,
  note = "OECD = Organisation for Economic Cooperation and Development"
) |>
  stringr::str_replace_all("<br>", "\\\\\n")

subtitle_style <-
  marquee::classic_style() |>
  marquee::modify_style(
    "dmd",
    weight = "semibold",
    background = col_diamond,
    color = col_ink,
    size = marquee::relative(1.1),
    padding = marquee::trbl(0, marquee::em(0.15))
  ) |>
  marquee::modify_style(
    "gld",
    weight = "bold",
    background = col_gold,
    color = col_ink,
    size = marquee::relative(1.1),
    padding = marquee::trbl(0, marquee::em(0.15))
  ) |>
  marquee::modify_style(
    "hbd",
    weight = "bold",
    background = col_hybrid,
    color = col_paper,
    size = marquee::relative(1.1),
    padding = marquee::trbl(0, marquee::em(0.15))
  )

subtitle_text <- "Open access (OA) research is free to read online and can be reused with few restrictions.\n
{.dmd Diamond}: OA journal, no author fee (APC).\\\n\\\n{.gld Gold}: OA journal, APC charged.\\\n\\\n{.hbd Hybrid}: subscription journal, APC to make an article OA."

systemfonts::register_variant(
  "inter",
  "Inter",
  features = systemfonts::font_feature(
    numbers = c("lining", "tabular")
  )
)

# Plot -----------------------------------------------------------------------------

formula <- ~ oecd_major | oa_status
tiles <-
  plot_data |>
  marimekko::fortify_marimekko(formula = formula, weight = n_dois)

p <-
  tiles |>
  ggplot2::ggplot() +
  marimekko::geom_marimekko(
    data = plot_data,
    ggplot2::aes(fill = oa_status, weight = n_dois),
    formula = formula,
    show.legend = FALSE,
    gap_y = 0.007,
    gap_x = 0.007 / 0.618,
    inherit.aes = FALSE
  ) +
  ggfittext::geom_fit_text(
    data = tiles,
    family = "inter",
    ggplot2::aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      label = .proportion |>
        scales::percent(0.1),
      color = dplyr::if_else(
        oa_status %in% c("Diamond", "Gold"),
        col_ink,
        col_paper
      )
    ),
    min.size = 10,
    size = 12,
    grow = FALSE,
    inherit.aes = TRUE
  ) +
  cols4all::scale_fill_discrete_c4a_cat("met.lakota") +
  ggplot2::scale_color_identity() +
  ggplot2::guides(x = ggplot2::guide_axis(position = "top")) +
  ggplot2::coord_fixed() +
  ggplot2::labs(
    fill = "**Open Acess Status**",
    title = "**Open Access Model Choices Differ Across OECD Fields of Science**",
    subtitle = subtitle_text,
    caption = caption_text
  ) +
  ggplot2::theme_minimal(
    base_family = "Atkinson Hyperlegible Next",
    base_size = 13,
    ink = col_ink,
    paper = col_paper
  ) +
  ggplot2::theme_sub_axis(
    title = ggplot2::element_blank(),
    text = ggplot2::element_text(size = ggplot2::rel(1.05))
  ) +
  ggplot2::theme_sub_axis_x(
    title = ggplot2::element_blank(),
    text = ggplot2::element_blank()
  ) +
  ggplot2::theme_sub_axis_y(
    text = ggplot2::element_text(
      hjust = 0,
      color = colorspace::lighten(col_ink, 0.3)
    )
  ) +
  ggplot2::theme_sub_panel(grid = ggplot2::element_blank()) +
  ggplot2::theme_sub_plot(
    title.position = "plot",
    title = marquee::element_marquee(
      size = ggplot2::rel(1.6),
      width = 0.98,
      margin = ggplot2::margin_part(b = 2)
    ),
    subtitle = marquee::element_marquee(
      size = ggplot2::rel(1.05),
      width = 0.98,
      color = colorspace::lighten(col_ink, 0.3),
      style = subtitle_style,
      margin = ggplot2::margin_part(b = 12)
    ),
    caption.position = "plot",
    caption = marquee::element_marquee(
      hjust = 0,
      size = rel(0.85),
      width = 1,
      color = colorspace::lighten(col_ink, 0.6),
      style = marquee::classic_style(align = "justified-left")
    ),
    margin = ggplot2::margin(10, 25, 10, 25)
  ) +
  ggplot2::coord_flip()

ggh4x::save_plot(
  plot = p,
  here::here("2026/w52", "2026_w52-oa_status.png"),
  width = 21,
  height = 25,
  units = "cm",
  dpi = 600
)
