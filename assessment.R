library(tidyverse)
library(rvest)
library(httr2)

###since wiki is blocked in my area, I have to download the wiki page as html and read locally.

html_file <- file.choose()

page <- read_html(html_file)


all_tables <- page %>%
  html_elements("table") %>%
  html_table(convert = FALSE)


### after checking the website, I found that 20 century and 21 century are put in two different tables, I just
### need to use the year(2001,1901) to match the data in table to find the two diffferent tables.
find_year_table <- function(tables, starting_year) {
  
  
  for (i in seq_along(tables)) {
    
    current_table <- tables[[i]]
    if (nrow(current_table) == 0 || ncol(current_table) == 0) {
      next
    }
    first_value <- current_table[[1]][1]
    first_year <- suppressWarnings(
      as.numeric(as.character(first_value))
    )
    if (!is.na(first_year) && first_year == starting_year) {
      return(current_table)
    }
  }
}

table_20_raw <- find_year_table(all_tables, 1901)
table_21_raw <- find_year_table(all_tables, 2001)


### I found there are a lot of [15], [a], or [b] in table, I need to remove them for better code performance.
clean_wiki_text <- function(x) {
  
  x %>%
    str_remove_all("\\[[^\\]]*\\]") %>%
    str_replace_all("\u00A0", " ") %>%
    str_squish()
}


### remove the sign before or after the number and get average of range.
death_to_number <- function(x) {
  x <- clean_wiki_text(x)
  result <- numeric(length(x))
  for (i in seq_along(x)) {
    numbers <- str_extract_all(
      x[i],
      "\\d[\\d,]*"
    )[[1]]
    numbers <- gsub(",", "", numbers)
    numbers <- as.numeric(numbers)
    if (length(numbers) == 0) {
      result[i] <- NA
    } else if (length(numbers) == 1) {
      result[i] <- numbers[1]
    } else {
      result[i] <- (numbers[1] + numbers[2]) / 2
    }
  }
  return(result)
}

stopifnot(
  death_to_number("12,000–15,000") == 13500,
  death_to_number("20,000+") == 20000,
  death_to_number(">5,000") == 5000
)

table(table_20_raw$Type, useNA = "ifany")
table(table_21_raw$Type, useNA = "ifany")

### clean those tables
clean_disaster_table <- function(tbl, century_name) {
  
  tbl <- tbl[, 1:6]
  
  names(tbl) <- c(
    "year_raw",
    "death_toll_raw",
    "event",
    "countries_affected",
    "type_raw",
    "date"
  )
  
  tbl <- tbl %>%
    mutate(
      year = as.numeric(year_raw),
      death_toll = death_to_number(death_toll_raw),
      
      # Directly use the Type column
      disaster_type = clean_wiki_text(type_raw),
      
      century = century_name
    )
  
  return(tbl)
}


disasters_20 <- clean_disaster_table(
  table_20_raw,
  "20th century"
)

disasters_21 <- clean_disaster_table(
  table_21_raw,
  "21st century"
)


### merge two talbes together
disasters <- bind_rows(
  disasters_20,
  disasters_21
) %>%
  arrange(year, desc(death_toll))
print(disasters)


### plot the table and design the style with help of ChatGPT. I choose the log plot for better visulaization.
maximum_year <- max(
  disasters$year,
  na.rm = TRUE
)

death_toll_plot <- ggplot(
  disasters,
  aes(
    x = year,
    y = death_toll,
    color = disaster_type
  )
) +
  geom_point(
    size = 2.8,
    alpha = 0.85
  ) +
  
  scale_x_continuous(
    breaks = seq(
      1900,
      ceiling(maximum_year / 10) * 10,
      by = 10
    )
  ) +
  
  # A logarithmic scale makes both smaller and larger disasters
  # visible on the same plot.
  scale_y_log10(
    labels = scales::label_comma()
  ) +
  
  labs(
    title = paste0(
      "Deadliest natural disasters listed by year, ",
      "1901–",
      maximum_year
    ),
    subtitle = paste(
      "Death-toll ranges were converted to midpoints;",
      "the y-axis uses a logarithmic scale"
    ),
    x = "Year",
    y = "Estimated death toll",
    color = "Kind of disaster",
    caption = paste(
      "Source: Wikipedia,",
      "'List of natural disasters by death toll'"
    )
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )


print(death_toll_plot)


# Save the plot.
ggsave(
  filename = "figures/natural_disasters_by_year.png",
  plot = death_toll_plot,
  width = 12,
  height = 7,
  dpi = 300
)
