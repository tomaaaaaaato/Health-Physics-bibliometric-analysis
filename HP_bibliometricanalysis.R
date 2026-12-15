setwd("C:/Users/FR/Desktop")

######################################
# 1. top 10 funders
######################################
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(RColorBrewer)
library(scales)
library(grid)

input_file <- "8_final.csv"
top_n <- 10

output_table <- "funder_statistics.csv"
output_figure <- "funder_donut_chart.pdf"

df <- read_csv(
  input_file,
  show_col_types = FALSE,
  na = c("", "NA")
)


df <- df %>%
  mutate(article_id = row_number())


# split Funding_Details
article_funder_df <- df %>%
  transmute(
    article_id,
    Funding_Details = coalesce(Funding_Details, "")
  ) %>%
  mutate(
    Funding_Details = str_remove_all(Funding_Details, '^["\']|["\']$'),
    Funding_Details = str_squish(Funding_Details)
  ) %>%
  separate_rows(Funding_Details, sep = "\\s*;\\s*") %>%
  mutate(funder = str_squish(Funding_Details)) %>%
  filter(!is.na(funder), funder != "") %>%
  distinct(article_id, funder)

total_articles <- nrow(df)

funded_articles <- article_funder_df %>%
  summarise(n = n_distinct(article_id)) %>%
  pull(n)

total_article_funder_records <- nrow(article_funder_df)


funder_statistics <- article_funder_df %>%
  count(funder, name = "article_count", sort = TRUE) %>%
  mutate(
    share_of_funder_records = article_count / total_article_funder_records,
    share_of_all_articles = article_count / total_articles,
    share_of_funded_articles = article_count / funded_articles
  )


funder_statistics_output <- funder_statistics %>%
  mutate(
    share_of_funder_records_percent = round(share_of_funder_records * 100, 2),
    share_of_all_articles_percent = round(share_of_all_articles * 100, 2),
    share_of_funded_articles_percent = round(share_of_funded_articles * 100, 2)
  ) %>%
  select(
    funding_source = funder,
    article_count,
    share_of_funder_records_percent,
    share_of_all_articles_percent,
    share_of_funded_articles_percent
  )

write_csv(funder_statistics_output, output_table)

top_funder_data <- funder_statistics %>%
  filter(funder != "University of Maryland") %>% # Exclude it because its recorded funding reflects Mass Spectrometry Center support.
  slice_head(n = top_n) %>%
  mutate(
    funder = factor(
      funder,
      levels = rev(funder)
    )
  )

remaining_statistics <- funder_statistics %>%
  filter(!funder %in% as.character(top_funder_data$funder)) %>%
  summarise(
    remaining_sources = n(),
    remaining_records = sum(article_count),
    remaining_percentage =
      remaining_records / total_article_funder_records
  )

print(remaining_statistics)


# Top 10 funding sources horizontal bar plot
funder_bar <- ggplot(
  top_funder_data,
  aes(
    x = article_count,
    y = funder
  )
) +
  geom_col(
    width = 0.7,
    fill = "steelblue"
  ) +
  geom_text(
    aes(label = article_count),
    hjust = -0.15,
    size = 4.5
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    title = "Top 10 Funding Sources",
    x = "Number of Articles",
    y = NULL
  ) +
  theme_classic() +
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold"
    ),
    axis.title.x = element_text(
      size = 13
    ),
    axis.text.x = element_text(
      size = 11
    ),
    axis.text.y = element_text(
      size = 12
    ),
    plot.margin = margin(10, 35, 10, 10)
  )

print(funder_bar)

ggsave(
  filename = "top10_funding_sources.pdf",
  plot = funder_bar,
  device = cairo_pdf,
  width = 11,
  height = 7,
  units = "in"
)


######################################
# 2. funding-keywords bubble chart
#######################################
library(tidyverse)
library(scales)
library(ggrepel)

df <- read.csv(
  "7_affiliationcleaned.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

df <- df %>%
  mutate(
    funded = !is.na(Funding_Details) & #If Funding Information Available
      str_trim(Funding_Details) != ""
  )

# Split keywords
keyword_long <- df %>%
  select(EID, Keywords, funded) %>%
  filter(
    !is.na(EID),
    !is.na(Keywords),
    str_trim(Keywords) != ""
  ) %>%
  separate_rows(Keywords, sep = ";") %>%
  mutate(
    keyword = str_squish(str_to_lower(Keywords))
  ) %>%
  filter(keyword != "") %>%
  
  # Count each keyword once per article
  distinct(EID, keyword, .keep_all = TRUE)

# Publication count and funding rate per keyword
keyword_summary <- keyword_long %>%
  group_by(keyword) %>%
  summarise(
    publications = n_distinct(EID),
    funded_publications = n_distinct(EID[funded]),
    funding_rate = funded_publications / publications,
    .groups = "drop"
  )

min_publications <- 30
top_n <- 25

# Top 25 Keywords with ≥30 Publications
bubble_data <- keyword_summary %>%
  filter(publications >= min_publications) %>%
  slice_max(
    order_by = funding_rate,
    n = top_n,
    with_ties = FALSE
  ) %>%
  arrange(funding_rate) %>%
  mutate(
    keyword = factor(keyword, levels = keyword)
  )

p <- ggplot(
  bubble_data,
  aes(
    x = funding_rate,
    y = keyword,
    size = publications
  )
) +
  geom_segment(
    aes(
      x = 0,
      xend = funding_rate,
      y = keyword,
      yend = keyword
    ),
    linewidth = 0.6,
    color = "grey75"
  ) +
  geom_point(
    alpha = 0.8
  ) +
  geom_text(
    aes(
      label = paste0(
        " ",
        percent(funding_rate, accuracy = 1),
        " (",
        funded_publications,
        "/",
        publications,
        " funded)"
      )
    ),
    hjust = -0.1,
    size = 3.5
  ) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(
      0,
      max(bubble_data$funding_rate) * 1.25
    ),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_size_continuous(
    name = "Publications",
    range = c(3, 12)
  ) +
  labs(
    title = "Research Topics with the Highest Funding Rates",
    subtitle = paste0(
      "Keywords with at least ",
      min_publications,
      " publications"
    ),
    x = "Funding rate",
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 18
    ),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

print(p)

ggsave(
  "keyword_funding_rate_bubble.pdf",
  p,
  width = 11,
  height = 8
)


#######################################
# 3. Annual publications and Annual average citations
#######################################
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)


df <- read_csv(
  "8_final.csv",
  show_col_types = FALSE
)


# Deduplicate by EID
article_df <- df %>%
  filter(
    !is.na(Year),
    !is.na(EID)
  ) %>%
  mutate(
    Year = as.integer(Year),
    EID = as.character(EID),
    cited_by_num = parse_number(as.character(Cited_by))
  ) %>%
  group_by(EID, Year) %>%
  summarise(
    cited_by_num = ifelse(
      all(is.na(cited_by_num)),
      0,
      max(cited_by_num, na.rm = TRUE)
    ),
    .groups = "drop"
  )


# Annual publication count and average citations
year_count <- article_df %>%
  group_by(Year) %>%
  summarise(
    annual_count = n_distinct(EID),
    annual_citations = sum(cited_by_num, na.rm = TRUE),
    annual_avg_citations = mean(cited_by_num, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  complete(
    Year = seq(
      min(Year, na.rm = TRUE),
      max(Year, na.rm = TRUE),
      by = 1
    ),
    fill = list(
      annual_count = 0,
      annual_citations = 0,
      annual_avg_citations = 0
    )
  ) %>%
  arrange(Year) %>%
  mutate(
    annual_avg_citations = round(annual_avg_citations, 2)
  )


write_csv(
  year_count,
  "annual_publication_citation_count.csv"
)

# left y-axis: Annual Publications
publication_step <- 50

publication_max <- ceiling(
  max(year_count$annual_count, na.rm = TRUE) /
    publication_step
) * publication_step

if (publication_max == 0) {
  publication_max <- publication_step
}

publication_breaks <- seq(
  0,
  publication_max,
  by = publication_step
)


# right y-axis: Annual Average Citations
citation_step <- 10

citation_max <- ceiling(
  max(year_count$annual_avg_citations, na.rm = TRUE) /
    citation_step
) * citation_step

if (citation_max == 0) {
  citation_max <- citation_step
}

scale_factor <- publication_max / citation_max

# Equal tick intervals on both left and right y-axes
n_intervals <- length(publication_breaks) - 1

citation_max <- ceiling(
  citation_max / (n_intervals * citation_step)
) * n_intervals * citation_step

citation_breaks <- seq(
  0,
  citation_max,
  length.out = length(publication_breaks)
)

# x-axis
year_min <- min(year_count$Year, na.rm = TRUE)
year_max <- max(year_count$Year, na.rm = TRUE)

year_breaks <- seq(
  year_min,
  year_max,
  by = 1
)


# dual y-axis plot
p <- ggplot(year_count, aes(x = Year)) +
  
  # Annual Publications：solid line + black-filled dots
  geom_line(
    aes(
      y = annual_count,
      linetype = "Annual Publications"
    ),
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_point(
    aes(
      y = annual_count,
      shape = "Annual Publications"
    ),
    size = 2.5,
    color = "black",
    fill = "black",
    stroke = 0.8
  ) +
  
  # Annual Average Citations：dashed line + white-filled dots
  geom_line(
    aes(
      y = annual_avg_citations * scale_factor,
      linetype = "Annual Average Citations"
    ),
    linewidth = 0.8,
    color = "black"
  ) +
  
  geom_point(
    aes(
      y = annual_avg_citations * scale_factor,
      shape = "Annual Average Citations"
    ),
    size = 2.5,
    color = "black",
    fill = "white",
    stroke = 1
  ) +
  
  scale_y_continuous(
    name = "Annual Publications",
    limits = c(0, publication_max),
    breaks = publication_breaks,
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.02)),
    sec.axis = sec_axis(
      ~ . / scale_factor,
      name = "Annual Average Citations",
      breaks = citation_breaks,
      labels = scales::number_format(accuracy = 1)
    )
  ) +
  
  scale_x_continuous(
    limits = c(year_min - 1.5, year_max + 1.5),
    breaks = year_breaks,
    expand = expansion(mult = c(0,0))
  ) +
  
  scale_shape_manual(
    name = NULL,
    breaks = c(
      "Annual Publications",
      "Annual Average Citations"
    ),
    values = c(
      "Annual Publications" = 21,
      "Annual Average Citations" = 21
    )
  ) +
  
  scale_linetype_manual(
    name = NULL,
    breaks = c(
      "Annual Publications",
      "Annual Average Citations"
    ),
    values = c(
      "Annual Publications" = "solid",
      "Annual Average Citations" = "dashed"
    )
  ) +
  
  guides(
    shape = guide_legend(
      override.aes = list(
        fill = c("black", "white"),
        color = c("black", "black"),
        linetype = c("solid", "dashed"),
        stroke = c(0.8, 1)
      ),
      order = 1
    ),
    linetype = guide_legend(
      override.aes = list(
        shape = c(21, 21),
        fill = c("black", "white"),
        color = c("black", "black"),
        stroke = c(0.8, 1)
      ),
      order = 1
    )
  ) +
  
  labs(
    title = "Annual Publications and Average Citations by Year",
    x = "Year"
  ) +
  
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    axis.title.x = element_text(face = "bold"),
    axis.title.y.left = element_text(
      face = "bold",
      margin = margin(r = 10)
    ),
    axis.title.y.right = element_text(
      face = "bold",
      margin = margin(l = 10)
    ),
    axis.text.x = element_text(
      angle = 90,
      vjust = 0.5,
      hjust = 1
    ),
    panel.grid.major.y = element_line(
      color = "grey85",
      linewidth = 0.4
    ),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = c(0.98, 0.98),
    legend.justification = c(1, 1),
    legend.background = element_rect(
      fill = scales::alpha("white", 0.85),
      color = "black",
      linewidth = 0.3
    ),
    legend.key = element_blank(),
    legend.text = element_text(size = 11),
    plot.margin = margin(
      t = 10,
      r = 15,
      b = 10,
      l = 10
    )
  )

print(p)

ggsave(
  filename = "annual_publications_and_average_citations.pdf",
  plot = p,
  width = 16,
  height = 7,
  device = cairo_pdf,
  bg = "white"
)



######################################
# 4. Top 20 Countries by Scientific Publication Participation
######################################
library(dplyr)
library(ggplot2)
library(scales)
library(writexl)

df <- read.csv(
  "C:/Users/FR/Desktop/6_fundercleaned.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

country_matchlist <- read.csv(
  "C:/Users/FR/Desktop/country_matchlist.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE,
  colClasses = "character"
)

# Clean country matchlist
country_matchlist <- country_matchlist %>%
  mutate(
    Name = tolower(trimws(Name)),
    Country = trimws(Country),
    Country = ifelse(is.na(Country), "", Country)
  ) %>%
  filter(!is.na(Name), Name != "") %>%
  distinct(Name, Country)

stopifnot(!anyDuplicated(country_matchlist$Name))


# Extract and clean countries
extract_countries <- function(x) {
  
  if (is.na(x) || trimws(x) == "") {
    return(character(0))
  }
  
  # Split affiliations
  affiliations <- trimws(
    unlist(strsplit(x, ";", fixed = TRUE))
  )
  
  affiliations <- affiliations[affiliations != ""]
  
  # Extract country names
  countries <- vapply(
    affiliations,
    function(a) {
      parts <- trimws(unlist(strsplit(a, ",", fixed = TRUE)))
      parts <- parts[parts != ""]
      
      if (length(parts) == 0) {
        return(NA_character_)
      }
      
      tail(parts, 1)
    },
    FUN.VALUE = character(1),
    USE.NAMES = FALSE
  )
  
  # Remove empty values
  countries <- countries[!is.na(countries) & countries != ""]
  
  # Match and replace country names
  idx <- match(tolower(countries), country_matchlist$Name)
  matched <- !is.na(idx)
  
  countries[matched] <- country_matchlist$Country[idx[matched]]
  
  # Remove invalid names and duplicates
  unique(countries[!is.na(countries) & countries != ""])
}


#Create publication-country data
country_list <- lapply(
  df$Affiliations,
  extract_countries
)

# Check vector lengths
stopifnot(
  length(country_list) == nrow(df),
  sum(lengths(country_list)) ==
    length(unlist(country_list, use.names = FALSE))
)

article_country <- data.frame(
  EID = rep(df$EID, lengths(country_list)),
  Year = rep(df$Year, lengths(country_list)),
  Country = unlist(country_list, use.names = FALSE),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Year = as.integer(Year),
    Country = trimws(Country)
  ) %>%
  filter(
    !is.na(EID),
    EID != "",
    !is.na(Country),
    Country != "",
    Year >= 1958,
    Year <= 2026
  ) %>%
  distinct(EID, Year, Country)

write.csv(
  article_country,
  file.path("C:/Users/FR/Desktop/Article_Country_Data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


#Overall country participation
country_summary <- article_country %>%
  group_by(Country) %>%
  summarise(
    Count = n_distinct(EID),
    .groups = "drop"
  ) %>%
  arrange(desc(Count), Country) %>%
  mutate(
    Rank = row_number(),
    Percentage = Count / sum(Count) * 100
  )


#Top 20 countries + Others
table2_raw <- country_summary %>%
  mutate(
    Country = if_else(Rank <= 20, Country, "Others")
  ) %>%
  group_by(Country) %>%
  summarise(
    Count = sum(Count),
    .groups = "drop"
  ) %>%
  arrange(Country == "Others", desc(Count), Country) %>%
  mutate(
    Percentage = Count / sum(Count) * 100
  )

table2 <- table2_raw %>%
  mutate(
    `Number of Participating Publications (%)` =
      sprintf(
        "%s (%.1f%%)",
        format(Count, big.mark = ",",
               trim = TRUE, scientific = FALSE),
        Percentage
      )
  ) %>%
  select(
    Country,
    `Number of Participating Publications (%)`
  )

print(table2, n = Inf)

write_xlsx(
  list(
    "Top 20 Countries" = table2,
    "Raw Data" = table2_raw,
    "All Countries" = country_summary
  ),
  file.path("C:/Users/FR/Desktop/Table2_Top20_Countries.xlsx")
)


period_levels <- c(
  "1958-1986",
  "1987-2006",
  "2007-2026"
)

article_country <- article_country %>%
  mutate(
    Period = case_when(
      Year >= 1958 & Year <= 1986 ~ period_levels[1],
      Year >= 1987 & Year <= 2006 ~ period_levels[2],
      Year >= 2007 & Year <= 2026 ~ period_levels[3],
      TRUE ~ NA_character_
    ),
    Period = factor(Period, levels = period_levels)
  )

article_country <- article_country %>%
  mutate(
    Period = case_when(
      Year <= 1984 ~ period_levels[1],
      Year <= 2004 ~ period_levels[2],
      Year <= 2026 ~ period_levels[3]
    ),
    Period = factor(Period, levels = period_levels)
  )


# Country participation by period
period_country <- article_country %>%
  group_by(Period, Country) %>%
  summarise(
    Count = n_distinct(EID),
    .groups = "drop"
  ) %>%
  group_by(Period) %>%
  arrange(desc(Count), Country, .by_group = TRUE) %>%
  mutate(
    Rank = row_number(),
    Percentage = Count / sum(Count) * 100
  ) %>%
  ungroup()


# Select Top 5 countries in each period
plot_data <- period_country %>%
  mutate(
    Country_Group = if_else(
      Rank <= 5, Country, "Others"
    )
  ) %>%
  group_by(Period, Country_Group) %>%
  summarise(
    Count = sum(Count),
    .groups = "drop"
  ) %>%
  group_by(Period) %>%
  mutate(
    Share = Count / sum(Count),
    Percentage = Share * 100
  ) %>%
  ungroup()


country_order <- country_summary %>%
  filter(
    Country %in%
      setdiff(unique(plot_data$Country_Group), "Others")
  ) %>%
  pull(Country)

palette <- c(
  "#4E79A7", "#F28E2B", "#59A14F",
  "#E15759", "#76B7B2", "#EDC949",
  "#AF7AA1", "#FF9DA7", "#9C755F",
  "#86BCB6", "#79706E", "#D37295",
  "#B6992D", "#499894", "#D4A6C8"
)

country_colors <- c(
  setNames(palette[seq_along(country_order)], country_order),
  "Others" = "#BDBDBD"
)

plot_data <- plot_data %>%
  mutate(
    Country_Group = factor(
      Country_Group,
      levels = c(country_order, "Others")
    )
  ) %>%
  group_by(Period) %>%
  arrange(
    Country_Group == "Others",
    desc(Percentage),
    .by_group = TRUE
  ) %>%
  mutate(
    Ymin = cumsum(Share) - Share,
    Ymax = cumsum(Share),
    Ymid = (Ymin + Ymax) / 2
  ) %>%
  ungroup() %>%
  mutate(X = as.numeric(Period))


#bar chart
p <- ggplot(plot_data) +
  
  geom_rect(
    aes(
      xmin = X - 0.325,
      xmax = X + 0.325,
      ymin = Ymin,
      ymax = Ymax,
      fill = Country_Group
    ),
    color = "white",
    linewidth = 0.4
  ) +
  
  geom_text(
    aes(
      x = X,
      y = Ymid,
      label = ifelse(
        Share >= 0.025,
        sprintf("%.1f%%", Percentage),
        ""
      )
    ),
    size = 4,
    color = "black"
  ) +
  
  scale_fill_manual(values = country_colors) +
  
  scale_x_continuous(
    breaks = 1:3,
    labels = period_levels
  ) +
  
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 1, 0.2),
    expand = expansion(mult = c(0, 0))
  ) +
  
  coord_cartesian(ylim = c(0, 1)) +
  
  labs(
    x = NULL,
    y = "Publication Participation by Country (%)",
    fill = "Country"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.text = element_text(color = "black", size = 12),
    axis.title = element_text(size = 14),
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 11),
    legend.position = "right",
    legend.key.size = grid::unit(0.5, "cm"),
    axis.line = element_line(color = "black", linewidth = 0.5)
  )

print(p)

ggsave(
  file.path("C:/Users/FR/Desktop/Geographic_Distribution_Top5.pdf"),
  plot = p,
  width = 8,
  height = 5,
  units = "in"
)


# 11. Geographic diversity by period
period_summary <- period_country %>%
  group_by(Period) %>%
  summarise(
    Total_Participation_Count = sum(Count),
    Number_of_Countries = n_distinct(Country),
    
    US_Count = sum(Count[Country == "United States"]),
    
    US_Share =
      US_Count / Total_Participation_Count * 100,
    
    Top5_Share =
      sum(Count[Rank <= 5]) /
      Total_Participation_Count * 100,
    
    Others_Share =
      sum(Count[Rank > 5]) /
      Total_Participation_Count * 100,
    
    Shannon_Index = -sum(
      (Count / sum(Count)) *
        log(Count / sum(Count))
    ),
    
    .groups = "drop"
  ) %>%
  left_join(
    article_country %>%
      group_by(Period) %>%
      summarise(
        Number_of_Publications = n_distinct(EID),
        .groups = "drop"
      ),
    by = "Period"
  ) %>%
  mutate(
    across(
      c(US_Share, Top5_Share, Others_Share, Shannon_Index),
      ~ round(.x, 2)
    )
  )

print(period_summary)


# 12. Verify results
percentage_check <- plot_data %>%
  group_by(Period) %>%
  summarise(
    Total_Percentage = sum(Percentage),
    .groups = "drop"
  )

stopifnot(
  abs(sum(table2_raw$Percentage) - 100) < 1e-8,
  all(abs(percentage_check$Total_Percentage - 100) < 1e-8),
  all(country_summary$Count <= n_distinct(article_country$EID)),
  !anyDuplicated(article_country[c("EID", "Country")])
)

print(percentage_check)


# 13. Export period analysis results
period_table <- plot_data %>%
  mutate(Country = as.character(Country_Group)) %>%
  select(Period, Country, Count, Percentage)

write_xlsx(
  list(
    "Top5 and Others" = period_table,
    "Geographic Diversity" = period_summary,
    "All Countries by Period" = period_country,
    "Percentage Check" = percentage_check
  ),
  file.path("C:/Users/FR/Desktop/Geographic_Distribution_by_Period.xlsx")
)


######################################
# 5. top15 and top 5 most productive authors
######################################
library(dplyr)
library(readr)
library(ggplot2)
library(stringr)
library(tidytext)

df <- read_csv(
  "C:/Users/FR/Desktop/8_final.csv",
  locale = locale(encoding = "UTF-8")
) %>%
  mutate(
    EID = as.character(EID),
    Author_full_names = as.character(Author_full_names),
    Year = as.integer(Year)
  ) %>%
  filter(
    !is.na(EID),
    EID != "",
    Year >= 1958,
    Year <= 2026
  )

#Extract authors
parse_authors <- function(x) {
  
  if (is.na(x) || str_trim(x) == "") {
    return(character(0))
  }
  
  authors <- str_squish(
    unlist(strsplit(x, ";", fixed = TRUE))
  )
  
  unique(authors[!is.na(authors) & authors != ""])
}

author_list <- lapply(
  df$Author_full_names,
  parse_authors
)

article_author_df <- data.frame(
  EID = rep(df$EID, lengths(author_list)),
  Year = rep(df$Year, lengths(author_list)),
  author_id_name = as.character(
    unlist(author_list, use.names = FALSE)
  ),
  stringsAsFactors = FALSE
) %>%
  distinct(EID, Year, author_id_name) %>%
  mutate(
    author_label = str_remove(
      author_id_name, "\\s*\\([^)]*\\)$"
    )
  )



#Top 15 most productive authors
top15_author_summary <- article_author_df %>%
  group_by(author_id_name, author_label) %>%
  summarise(
    article_count = n_distinct(EID),
    .groups = "drop"
  ) %>%
  arrange(desc(article_count), author_id_name) %>%
  slice_head(n = 15)

print(top15_author_summary, n = Inf)

write_csv(
  top15_author_summary,
  "C:/Users/FR/Desktop/top15_most_productive_authors.csv"
)

p <- ggplot(
  top15_author_summary,
  aes(
    x = article_count,
    y = reorder(author_id_name, article_count)
  )
) +
  geom_col(fill = "steelblue") +
  
  geom_text(
    aes(label = article_count),
    hjust = -0.2,
    size = 4
  ) +
  
  scale_y_discrete(
    labels = function(x) {
      str_remove(x, "\\s*\\([^)]*\\)$")
    }
  ) +
  
  labs(
    title = "Top 15 Most Productive Authors",
    x = "Number of Articles",
    y = "Author"
  ) +
  
  theme_minimal(base_size = 14) +
  
  coord_cartesian(
    xlim = c(
      0,
      max(top15_author_summary$article_count) * 1.15
    )
  )

ggsave(
  "C:/Users/FR/Desktop/top15_most_productive_authors.pdf",
  plot = p,
  width = 10,
  height = 7,
  units = "in"
)


#three periods
period_levels <- c(
  "2007-2026",
  "1987-2006",
  "1958-1986"
)

article_author_year_df <- article_author_df %>%
  mutate(
    period20 = case_when(
      Year >= 1958 & Year <= 1986 ~ "1958-1986",
      Year >= 1987 & Year <= 2006 ~ "1987-2006",
      Year >= 2007 & Year <= 2026 ~ "2007-2026",
      TRUE ~ NA_character_
    ),
    period20 = factor(
      period20,
      levels = period_levels
    )
  ) %>%
  filter(!is.na(period20))


#Top 5 authors in each period
top5_authors_by_20years <- article_author_year_df %>%
  group_by(period20, author_id_name, author_label) %>%
  summarise(
    article_count = n_distinct(EID),
    .groups = "drop"
  ) %>%
  group_by(period20) %>%
  arrange(
    desc(article_count),
    author_id_name,
    .by_group = TRUE
  ) %>%
  slice_head(n = 5) %>%
  ungroup()

print(top5_authors_by_20years, n = Inf)

write_csv(
  top5_authors_by_20years,
  "C:/Users/FR/Desktop/top5_authors_by_20years.csv"
)

p20 <- ggplot(
  top5_authors_by_20years,
  aes(
    x = article_count,
    y = reorder_within(
      author_id_name,
      article_count,
      period20
    )
  )
) +
  geom_col(fill = "steelblue") +
  
  geom_text(
    aes(label = article_count),
    hjust = -0.2,
    size = 3.5
  ) +
  
  scale_y_discrete(
    labels = function(x) {
      x <- str_remove(x, "___.*$")
      str_remove(x, "\\s*\\([^)]*\\)$")
    }
  ) +
  
  facet_wrap(
    ~ period20,
    scales = "free_y",
    ncol = 1
  ) +
  
  labs(
    title = "Top 5 Most Productive Authors by Period",
    x = "Number of Articles",
    y = "Author"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    strip.text = element_text(face = "bold")
  ) +
  
  coord_cartesian(
    xlim = c(
      0,
      max(top5_authors_by_20years$article_count) * 1.2
    )
  )

ggsave(
  "C:/Users/FR/Desktop/top5_authors_by_20years.pdf",
  plot = p20,
  width = 10,
  height = 8,
  units = "in"
)



######################################
# 6. three-field/Sanky Plot
######################################
library(bibliometrix)
biblioshiny()

#https://mp.weixin.qq.com/s/bWuzM9EWdilmciBn7SSfuQ
#https://mp.weixin.qq.com/s/YnKEwm1AT_3_g8rDO-2J2A
#https://mp.weixin.qq.com/s/2X0QyNnOvWPrc0Gv6qVjsA


library(bibliometrix)
library(dplyr)
library(plotly)
library(htmlwidgets)

df <- read.csv(
  "C:/Users/FR/Desktop/6_fundercleaned.csv", #Change the name of Keywords to Author Keywords.
  fileEncoding = "UTF-8",
  check.names = FALSE,
  stringsAsFactors = FALSE
)

df$`Source title` <- "Health Physics"
df$`Abbreviated Source Title` <- "Health Phys" 
df$Source <- "Scopus" #add missing columns

write.csv(
  df,
  "C:/Users/FR/Desktop/6_fundercleaned1.csv", 
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

#https://www.bibliometrix.org/vignettes/Data-Importing-and-Converting.html
M <- convert2df(
  "C:/Users/FR/Desktop/6_fundercleaned1.csv",
  dbsource = "scopus",
  format = "csv"
)

article_country <- read.csv(
  "C:/Users/FR/Desktop/Article_Country_Data.csv", #from step 4
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

#Combine countries within each publication
country_data <- article_country %>%
  filter(
    !is.na(EID),
    EID != "",
    !is.na(Country),
    Country != ""
  ) %>%
  group_by(EID) %>%
  summarise(
    Country = paste(unique(Country), collapse = ";"),
    .groups = "drop"
  )

#Match cleaned countries to bibliographic data
M$Country <- country_data$Country[
  match(
    tolower(trimws(M$UT)), # UT = Scopus EID
    tolower(trimws(country_data$EID))
  )
]

# Three-Field Plot
p <- threeFieldsPlot(
  M,
  fields = c("Country", "AU", "DE"), # DE = Author Keywords
  n = c(5, 6, 10)
)

p <- p %>%
  layout(
    title = list(
      text = "Country–Author–Keyword Three-Field Plot",
      font = list(size = 20)
    ),
    font = list(size = 12),
    margin = list(
      l = 80,
      r = 80,
      t = 100,
      b = 80
    ),
    width = 1400,
    height = 800
  )

p

#save to html then to pdf
htmlwidgets::saveWidget(
  p,
  file = "C:/Users/FR/Desktop/threefield_author.html",
  selfcontained = TRUE
)

######################################
# 7. affiliation trend
######################################
library(dplyr)
library(readr)
library(stringr)
library(tidyr)
library(ggplot2)
library(grid)

raw <- read_csv(
  "C:/Users/FR/Desktop/7_affiliationcleaned.csv",
  locale = locale(encoding = "UTF-8"),
  col_types = cols(EID = col_character()),
  show_col_types = FALSE
)
stopifnot(all(c("EID", "Year", "Affiliations") %in% names(raw)))

# Create publication-institution pairs
institution_clean_final <- raw %>%
  transmute(EID = str_trim(EID), Year = as.integer(Year),
            Institution = as.character(Affiliations)) %>%
  filter(!is.na(EID), EID != "", between(Year, 1958, 2026),
         !is.na(Institution)) %>%
  separate_rows(Institution, sep = ";") %>%
  mutate(Institution = str_squish(Institution)) %>%
  filter(Institution != "") %>%
  distinct(EID, Year, Institution) %>%
  arrange(Year, EID, Institution)

stopifnot(nrow(institution_clean_final) > 0,
          !anyDuplicated(institution_clean_final[c("EID", "Institution")]))

write_csv(institution_clean_final,
          "C:/Users/FR/Desktop/Institution_Year.csv")

# Rank all institutions across the entire study period
all_inst <- institution_clean_final %>%
  distinct(EID, Institution) %>%
  count(Institution, name = "Total_Articles") %>%
  arrange(desc(Total_Articles), Institution) %>%
  mutate(Rank = row_number()) %>%
  select(Rank, Institution, Total_Articles)

top10_inst <- all_inst %>%
  slice_head(n = 10)

top10_names <- top10_inst$Institution

# three inclusive periods
period_levels <- c("1958-1986", "1987-2006", "2007-2026")
period_top10 <- institution_clean_final %>%
  mutate(Period = case_when(
    Year >= 1958 & Year <= 1986 ~ period_levels[1],
    Year >= 1987 & Year <= 2006 ~ period_levels[2],
    Year >= 2007 & Year <= 2026 ~ period_levels[3],
    TRUE ~ NA_character_
  )) %>%
  filter(Institution %in% top10_names, !is.na(Period)) %>%
  distinct(EID, Period, Institution) %>%
  count(Period, Institution, name = "Articles") %>%
  mutate(Period = factor(Period, levels = period_levels)) %>%
  tidyr::complete(Institution = top10_names, Period,
                  fill = list(Articles = 0L)) %>%
  mutate(Institution = factor(Institution, levels = top10_names)) %>%
  arrange(Institution, Period)

# Verify totals across periods
period_check <- period_top10 %>%
  group_by(Institution) %>%
  summarise(Period_Total = sum(Articles), .groups = "drop") %>%
  mutate(Institution = as.character(Institution)) %>%
  left_join(top10_inst, by = "Institution")
stopifnot(all(period_check$Period_Total == period_check$Total_Articles))
print(period_top10, n = Inf)

original_palette <- c(
  "#B9181A", "#BEB8DC", "#EFE342", "#4995C6", "#E1491A",
  "#EC748B", "#7E318A", "#C4A751", "#00BEBE", "#68B952"
)
my_colors <- setNames(original_palette[seq_along(top10_names)], top10_names)

# publication counts across periods
p <- ggplot(period_top10,
            aes(x = Period, y = Articles, group = Institution,
                color = Institution)) +
  geom_line(linewidth = 1.2, alpha = 0.95) +
  geom_point(size = 3.2) +
  scale_color_manual(values = my_colors) +
  scale_x_discrete(expand = expansion(mult = c(0.05, 0.05)), drop = FALSE) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.08))) +
  labs(x = NULL, y = "Number of Publications", color = NULL) +
  theme_classic(base_size = 13) +
  theme(
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 11),
    axis.title.y = element_text(size = 13, margin = margin(r = 10)),
    legend.position = "right",
    legend.text = element_text(size = 10),
    legend.key.height = unit(0.7, "cm"),
    axis.line = element_line(linewidth = 0.6),
    axis.ticks = element_line(linewidth = 0.5),
    panel.grid.major.y = element_line(linewidth = 0.3, linetype = "dashed"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(15, 20, 15, 15)
  )
print(p)

write_csv(all_inst,"C:/Users/FR/Desktop/All_Institutions_Ranking.csv")
write_csv(period_top10,
          "C:/Users/FR/Desktop/Top10_Institution_Publications_by_Period.csv")
ggsave("C:/Users/FR/Desktop/Top10_Institution_Publications_by_Period.pdf",
       plot = p, width = 10, height = 6, units = "in")




######################################
# 8. keywords and chemicals trend
######################################
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(bibliometrix)
library(plotly)
library(htmlwidgets)
library(wordcloud)
library(RColorBrewer)

raw <- read_csv(
  "C:/Users/FR/Desktop/7_affiliationcleaned.csv",
  locale = locale(encoding = "UTF-8"),
  col_types = cols(EID = col_character()),
  show_col_types = FALSE
)
stopifnot(all(c("EID", "Year", "Keywords") %in% names(raw)))

df <- raw %>%
  mutate(EID = str_trim(EID), Year = as.integer(Year)) %>%
  dplyr::filter(!is.na(EID), EID != "", Year >= 1958, Year <= 2026)
stopifnot(nrow(df) > 0, !anyDuplicated(df$EID))

find_field <- function(candidates, required = TRUE) {
  normalize <- function(x) tolower(gsub("[^a-zA-Z0-9]", "", x))
  i <- match(normalize(candidates), normalize(names(df)))
  i <- i[!is.na(i)]
  if (length(i)) return(names(df)[i[1]])
  if (required) stop("Missing column: ", paste(candidates, collapse = " / "))
  NULL
}
chemical_field <- find_field(c("Chemicals", "Chemicals/CAS", "CAS"))
cas_field <- find_field(c("CAS", "Chemicals/CAS", "Chemicals"))
cat("Chemical evolution field:", chemical_field, "\n")
cat("Chemical word cloud field:", cas_field, "\n")

# Split only by semicolons
term_pairs <- function(field) {
  df %>%
    transmute(EID, Year, term = as.character(.data[[field]])) %>%
    tidyr::separate_rows(term, sep = ";") %>%
    mutate(term = str_trim(term)) %>%
    dplyr::filter(!is.na(term), term != "") %>%
    distinct(EID, Year, term)
}

M <- bibliometrix::convert2df(
  "C:/Users/FR/Desktop/7_affiliationcleaned.csv",
  dbsource = "scopus",
  format = "csv",
  remove.duplicates = FALSE
)


M <- M %>%
  mutate(PY = as.integer(PY)) %>%
  dplyr::filter(!is.na(UT), str_trim(UT) != "",
                PY >= 1958, PY <= 2026)

# Check that conversion retained the same set of publications.
stopifnot(all(c("UT", "PY", "SR") %in% names(M)))
eid_key <- function(x) toupper(str_trim(as.character(x)))
stopifnot(!anyDuplicated(eid_key(df$EID)),
          !anyDuplicated(eid_key(M$UT)),
          nrow(M) == nrow(df),
          setequal(eid_key(M$UT), eid_key(df$EID)))
idx <- match(eid_key(M$UT), eid_key(df$EID))
stopifnot(all(as.integer(M$PY) == df$Year[idx]))


make_M <- function(field) {
  terms <- term_pairs(field) %>%
    group_by(EID) %>%
    summarise(DE = paste(term, collapse = ";"), .groups = "drop")
  out <- M
  out$DE <- terms$DE[match(eid_key(out$UT), eid_key(terms$EID))]
  # Keep any raw keyword alias consistent with the analysis field.
  if ("DE_raw" %in% names(out)) out$DE_raw <- out$DE
  out <- out[!is.na(out$DE) & out$DE != "", , drop = FALSE]
  stopifnot(nrow(out) > 0)
  out
}

# Inclusive periods: 1958-1986, 1987-2006, 2007-2026
period_levels <- c("1958-1986", "1987-2006", "2007-2026")
years <- c(1986, 2006)

# 4. Shared thematic evolution function
run_evolution <- function(M, title, n = 500, minFreq = 3) {
  period <- cut(M$PY, breaks = c(1957, years, 2026),
                labels = period_levels, right = TRUE)
  cat("\n", title, "\n", sep = "")
  print(table(period))
  if (any(table(period) == 0)) stop("No valid terms in at least one period: ", title)
  nexus <- bibliometrix::thematicEvolution(
    M = M, 
    field = "DE", 
    years = years,
    n = n, 
    minFreq = minFreq, 
    size = 0.5,
    ngrams = 1, 
    stemming = FALSE, 
    n.labels = 3,
    repel = TRUE, 
    remove.terms = NULL, 
    synonyms = NULL,
    cluster = "louvain", 
    seed = 1234,
    assign.evolution.colors = list(assign = TRUE, alpha = 0.5)
  )
  
  if (is.null(nexus) ||
      (!is.null(nexus$check) && !isTRUE(nexus$check)) ||
      is.null(nexus$Nodes) || is.null(nexus$Edges) ||
      NROW(nexus$Nodes) == 0 || NROW(nexus$Edges) == 0) {
    stop("No valid thematic evolution for ", title, ". Check minFreq and period counts.")
  }
  
  p <- bibliometrix::plotThematicEvolution(nexus$Nodes, nexus$Edges, min.flow = 0) %>%
    plotly::layout(
      title = list(text = title, x = 0.5, xanchor = "center",
                   font = list(family = "Arial", size = 24)),
      font = list(family = "Arial", size = 14),
      margin = list(l = 80, r = 80, t = 120, b = 70),
      width = 1800, height = 1000, autosize = FALSE
    )
  list(nexus = nexus, plot = p)
}

write_table <- function(x, path) {
  if (is.data.frame(x) || is.matrix(x)) {
    x <- as.data.frame(x)
    # Some bibliometrix versions return list columns with associated words.
    for (i in seq_along(x)) {
      if (is.list(x[[i]])) {
        x[[i]] <- vapply(x[[i]], function(v) paste(unlist(v), collapse = ";"), character(1))
      }
    }
    readr::write_csv(x, path, na = "")
  }
}

save_evolution <- function(result, nodes_file, edges_file, data_file, html_file, pdf_file) {
  write_table(result$nexus$Nodes, nodes_file)
  write_table(result$nexus$Edges, edges_file)
  write_table(result$nexus$Data, data_file)
  # If Pandoc is unavailable, keep the HTML and its separate dependency folder.
  tryCatch(
    htmlwidgets::saveWidget(result$plot, html_file, selfcontained = TRUE),
    error = function(e) {
      message("Self-contained HTML unavailable: ", conditionMessage(e))
      htmlwidgets::saveWidget(result$plot, html_file, selfcontained = FALSE)
    }
  )
}

# Chemical word cloud
word_count <- term_pairs(cas_field) %>%
  count(term, name = "count") %>%
  rename(keyword = term) %>%
  arrange(desc(count), keyword)
stopifnot(nrow(word_count) > 0)
write_csv(word_count, "C:/Users/FR/Desktop/chemical_word_count_final.csv")

word_count_top <- slice_head(word_count, n = 50)
my_colors <- rep(c("#B9181A", "#4995C6", "#68B952", "#7E318A",
                   "#E1491A", "#00BEBE", "#C4A751", "#EC748B",
                   "#5264A8", "#8C564B", "#D45087", "#00876C",
                   "#F28E2B", "#6A4C93", "#80B1D3", "#A6A33D",
                   "#BC5090", "#386CB0", "#E76F51", "#59A14F",
                   "#9C755F", "#D65DB1", "#3C5488", "#B07AA1",
                   "#008B8B", "#FF9671", "#4B7F52", "#C44E52",
                   "#8172B3", "#CCB974"), length.out = nrow(word_count_top))

cloud_device <- if (capabilities("cairo")) {
  grDevices::cairo_pdf
} else {
  grDevices::pdf
}

cloud_device(
  "C:/Users/FR/Desktop/chemical_wordcloud.pdf",
  width = 9,
  height = 6
)

tryCatch({
  set.seed(123)
  wordcloud::wordcloud(
    words = word_count_top$keyword,
    freq = word_count_top$count,
    min.freq = 1,
    max.words = nrow(word_count_top),
    random.order = FALSE,
    random.color = FALSE,
    rot.per = 0,
    scale = c(3.2, 0.4),
    colors = my_colors,
    ordered.colors = TRUE
  )
}, finally = grDevices::dev.off())


#Keywords thematic evolution
M_keywords <- make_M("Keywords")
result_keywords <- run_evolution(M_keywords,
                                 "Thematic Evolution of Keywords, 1958-2026", n = 500, minFreq = 3)
nexus_keywords <- result_keywords$nexus
p_keywords <- result_keywords$plot
print(p_keywords)
save_evolution(result_keywords,
               #"C:/Users/FR/Desktop/keyword_thematic_evolution_nodes.csv",
               #"C:/Users/FR/Desktop/keyword_thematic_evolution_edges.csv",
               #"C:/Users/FR/Desktop/keyword_thematic_evolution_relationships.csv",
               "C:/Users/FR/Desktop/keyword_thematic_evolution.html")

# Chemicals thematic evolution
M_chem <- make_M(chemical_field)
result_chem <- run_evolution(M_chem,
                             "Thematic Evolution of Chemicals, 1958-2026", n = 250, minFreq = 3)
nexus_chem <- result_chem$nexus
p_chem <- result_chem$plot
print(p_chem)
save_evolution(result_chem,
               #"C:/Users/FR/Desktop/chemical_thematic_evolution_nodes.csv",
               #"C:/Users/FR/Desktop/chemical_thematic_evolution_edges.csv",
               #"C:/Users/FR/Desktop/chemical_thematic_evolution_relationships.csv",
               "C:/Users/FR/Desktop/chemical_thematic_evolution.html")
