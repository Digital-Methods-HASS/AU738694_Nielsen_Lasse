This is the code that was used to make the Immigration.gif as well as combining the data from Ukraine and Iran into one:
# ============================================================
# Immigration from Iran and Ukraine to Denmark, 1980–2025
# Data source: Statistics Denmark
# ============================================================


# 1. Load packages --------------------------------------------------------

library(tidyverse)
library(gganimate)
library(gifski)
library(scales)


# 2. Function for importing and cleaning each CSV file -------------------

read_immigration_data <- function(file_name, country_name) {

  data <- read_delim(
    file = file_name,
    delim = ";",
    skip = 2,
    show_col_types = FALSE,
    trim_ws = TRUE
  )

  # Rename the first four columns
  names(data)[1:4] <- c(
    "country",
    "citizenship",
    "sex",
    "age"
  )

  data |>

    # Fill down country, citizenship and sex because Statistics Denmark
    # leaves repeated category names blank
    fill(country, citizenship, sex) |>

    # Remove blank rows and the Statistics Denmark footnote
    filter(
      !is.na(age),
      age != "",
      !str_detect(country, "^Tallene fra")
    ) |>

    # Convert the year columns from wide format to long format
    pivot_longer(
      cols = matches("^\\d{4}$"),
      names_to = "year",
      values_to = "immigrants"
    ) |>

    # Convert years and immigration values to numbers
    mutate(
      country = country_name,
      year = as.integer(year),
      immigrants = as.numeric(immigrants)
    ) |>

    # Add together all age groups, sexes and citizenship categories
    group_by(country, year) |>

    summarise(
      immigrants = sum(immigrants, na.rm = TRUE),
      .groups = "drop"
    )
}


# 3. Import the two datasets ---------------------------------------------

iran <- read_immigration_data(
  file_name = "Iran.csv",
  country_name = "Iran"
)

ukraine <- read_immigration_data(
  file_name = "Ukraine total.csv",
  country_name = "Ukraine"
)


# 4. Combine Iran and Ukraine --------------------------------------------

immigration <- bind_rows(
  iran,
  ukraine
)


# Keep only the two intended countries
immigration <- immigration |>
  filter(country %in% c("Iran", "Ukraine"))


# Inspect the combined dataset
print(immigration)
glimpse(immigration)


# Check that each country has one observation per year
immigration |>
  count(country)


# 5. Create the animated graph -------------------------------------------

immigration_plot <- ggplot(
  immigration,
  aes(
    x = year,
    y = immigrants,
    colour = country,
    group = country
  )
) +

  geom_line(
    linewidth = 1.5
  ) +

  geom_point(
    size = 2.5
  ) +

  scale_x_continuous(
    breaks = seq(1980, 2025, by = 5),
    limits = c(1980, 2025)
  ) +

  scale_y_continuous(
    labels = label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = expansion(
      mult = c(0, 0.1)
    )
  ) +

  labs(
    title = "Immigration to Denmark from Iran and Ukraine",
    subtitle = "Development up to {frame_along}",
    x = "Year",
    y = "Number of immigrants",
    colour = "Country",
    caption = "Source: Statistics Denmark"
  ) +

  theme_minimal(
    base_size = 16
  ) +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 22
    ),
    plot.subtitle = element_text(
      size = 16
    ),
    axis.title = element_text(
      size = 15
    ),
    axis.text = element_text(
      size = 13
    ),
    legend.position = "bottom",
    legend.title = element_text(
      size = 14
    ),
    legend.text = element_text(
      size = 13
    )
  ) +

  transition_reveal(
    along = year
  )


# 6. Render the animation -------------------------------------------------

immigration_gif <- animate(
  immigration_plot,
  nframes = 240,
  fps = 20,
  width = 1200,
  height = 800,
  renderer = gifski_renderer()
)


# 7. Save the GIF ---------------------------------------------------------

anim_save(
  filename = "Iran_Ukraine_immigration.gif",
  animation = immigration_gif
)
