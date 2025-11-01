# Sentiment Analysis Functions
# ============================================================
# INSTRUCTIONS: These functions work together to perform multi-lexicon,
# multi-resolution sentiment analysis on modern or historical texts.
#
# NOTE: Functions are in RANDOM ORDER by design
# ============================================================
library(here)
library(tidyverse)
library(tidytext)
library(patchwork)
library(scales)

# ============================================================================
# Block 0
# ============================================================================


SENTIMENT_PALETTE <- "plasma"

sentiment_theme <- theme_minimal() +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 8),
    axis.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 10),
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 7, hjust = 0, color = "gray40")
  )

DATA_CAPTION <- paste(
  "Text data: Project Gutenberg",
  "Historical lexicons: Stanford SocialSent",
  "Modern lexicons: tidytext",
  sep = " | "
)

GEOM_LINE_RAW <- list(alpha = 0.4, linewidth = 0.5)
GEOM_SMOOTH_STYLE <- list(se = FALSE, linewidth = 1.0, alpha = 0.9)
GEOM_LINE_ONLY <- list(alpha = 0.7, linewidth = 0.5)


# ============================================================================
# Function 1
# ============================================================================

load_socialsent_lexicon <- function(decade, data_dir) {
  file_path <- file.path(data_dir, paste0(decade, ".tsv"))
  if (!file.exists(file_path)) {
    stop("SocialSent file not found: ", file_path)
  }

  read_tsv(
    file_path,
    col_names = c("word", "sentiment_score"),
    col_types = "cd",
    show_col_types = FALSE
  ) |>
    mutate(decade = decade) |>
    filter(!is.na(word), !is.na(sentiment_score))
}

# ============================================================================
# Function 2
# ============================================================================

plot_resolution_comparison <- function(sentiment_data) {
  cleaned_data <- sentiment_data |>
    standardize_resolution_labels("long") |>
    standardize_lexicon_labels()

  cleaned_data |>
    ggplot(aes(x = normalized_progress, y = sentiment,
               color = lexicon_clean)) +
    geom_line(
      alpha = GEOM_LINE_RAW$alpha,
      linewidth = GEOM_LINE_RAW$linewidth
    ) +
    geom_smooth(
      se = GEOM_SMOOTH_STYLE$se,
      linewidth = GEOM_SMOOTH_STYLE$linewidth,
      alpha = GEOM_SMOOTH_STYLE$alpha
    ) +
    facet_grid(resolution_clean ~ book, scales = "free_y") +
    scale_color_viridis_d(option = SENTIMENT_PALETTE, end = 0.7) +
    scale_x_continuous(labels = percent_format()) +
    labs(
      title = "Sentiment Analysis: Resolution Comparison Across Lexicons",
      subtitle = "Each row = resolution, each column = book, lines = lexicon",
      x = "Narrative Progress (%)",
      y = "Net Sentiment Score",
      color = "Lexicon",
      caption = DATA_CAPTION
    ) +
    sentiment_theme
}

# ============================================================================
# Function 3
# ============================================================================

calculate_sentiment_scores <- function(book_data, lexicon_data, lexicon_type,
                                       block_size) {

  if (lexicon_type == "historical") {
    book_data |>
      inner_join(
        lexicon_data |> select(word, sentiment_score),
        by = "word",
        relationship = "many-to-many"
      ) |>
      group_by(index = linenumber %/% block_size) |>
      summarise(
        sentiment = sum(sentiment_score, na.rm = TRUE),
        total_words = n(),
        .groups = "drop"
      )

  } else if (lexicon_type == "afinn") {
    book_data |>
      inner_join(lexicon_data, by = "word",
                 relationship = "many-to-many") |>
      group_by(index = linenumber %/% block_size) |>
      summarise(
        sentiment = sum(value, na.rm = TRUE),
        total_words = n(),
        .groups = "drop"
      )

  } else {
    book_data |>
      inner_join(lexicon_data, by = "word",
                 relationship = "many-to-many") |>
      mutate(score = case_when(
        sentiment == "positive" ~ 1,
        sentiment == "negative" ~ -1,
        TRUE ~ 0
      )) |>
      group_by(index = linenumber %/% block_size) |>
      summarise(
        sentiment = sum(score, na.rm = TRUE),
        total_words = n(),
        .groups = "drop"
      )
  }
}

# ============================================================================
# Function 4
# ============================================================================

create_all_sentiment_plots <- function(sentiment_data) {
  plots <- list(
    lexicon_comparison = plot_lexicon_comparison(sentiment_data),
    resolution_comparison = plot_resolution_comparison(sentiment_data),
    book_focused = plot_book_focused(sentiment_data),
    sentiment_heatmap = plot_sentiment_heatmap(sentiment_data),
    historical_differences = plot_historical_differences(sentiment_data)
  )

  invisible(map(plots, print))
  invisible(plots)
}

# ============================================================================
# Function 5
# ============================================================================

plot_sentiment_heatmap <- function(sentiment_data) {
  sentiment_summary <- sentiment_data |>
    group_by(book, lexicon, block_size) |>
    summarise(
      median_sentiment = median(sentiment, na.rm = TRUE),
      q25_sentiment = quantile(sentiment, 0.25, na.rm = TRUE),
      q75_sentiment = quantile(sentiment, 0.75, na.rm = TRUE),
      total_sentiment = sum(sentiment, na.rm = TRUE),
      .groups = "drop"
    ) |>
    standardize_resolution_labels("short") |>
    mutate(
      sentiment_quartile = case_when(
        median_sentiment <= quantile(median_sentiment, 0.25, na.rm = TRUE) ~
          "Q1 (Lowest 25%)",
        median_sentiment <= quantile(median_sentiment, 0.50, na.rm = TRUE) ~
          "Q2 (25-50%)",
        median_sentiment <= quantile(median_sentiment, 0.75, na.rm = TRUE) ~
          "Q3 (50-75%)",
        TRUE ~ "Q4 (Highest 25%)"
      ),
      sentiment_quartile = factor(
        sentiment_quartile,
        levels = c("Q1 (Lowest 25%)", "Q2 (25-50%)",
                   "Q3 (50-75%)", "Q4 (Highest 25%)")
      ),
      median_label = round(median_sentiment, 1),
      iqr_label = paste0(
        "(", round(q25_sentiment, 1), " to ", round(q75_sentiment, 1), ")"
      ),
      text_color = case_when(
        sentiment_quartile %in% c("Q1 (Lowest 25%)", "Q2 (25-50%)") ~ "white",
        TRUE ~ "black"
      )
    )

  sentiment_summary |>
    ggplot(aes(x = resolution_clean, y = lexicon, fill = sentiment_quartile)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(
      aes(label = median_label, color = text_color),
      fontface = "bold", size = 4, vjust = -0.3
    ) +
    geom_text(
      aes(label = iqr_label, color = text_color),
      fontface = "plain", size = 3.2, vjust = 1.5
    ) +
    scale_color_identity() +
    scale_fill_viridis_d(
      option = SENTIMENT_PALETTE,
      end = 0.9,
      name = "Sentiment\nQuartile"
    ) +
    facet_wrap(~book, ncol = 2) +
    labs(
      title = "Sentiment Analysis Heatmap: Quartile-Based Sentiment Categories",
      subtitle = paste(
        "Large number = median,",
        "small number = 25th to 75th percentile range"
      ),
      x = "Resolution",
      y = "Lexicon",
      caption = DATA_CAPTION
    ) +
    sentiment_theme +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

# ============================================================================
# Function 6
# ============================================================================

calculate_multiple_lexicons <-
  function(data,
           lexicons = c("bing", "afinn"),
           block_size = 500,
           book_metadata = NULL,
           historical_path = "../data/socialsent_historical_lexicons") {

    if (length(block_size) == 1) {
      lexicons |>
        map(\(lex) {
          calculate_sentiment_resolution(
            data = data,
            block_size = block_size,
            resolution_name = paste(block_size, "lines"),
            lexicon = lex,
            book_metadata = book_metadata,
            historical_path = historical_path
          )
        }) |>
        list_rbind()

    } else {
      expand_grid(
        lexicon = lexicons,
        block_size = block_size
      ) |>
        pmap_dfr(\(lexicon, block_size) {
          calculate_sentiment_resolution(
            data = data,
            block_size = block_size,
            resolution_name = paste(block_size, "lines"),
            lexicon = lexicon,
            book_metadata = book_metadata,
            historical_path = historical_path
          )
        })
    }
  }

# ============================================================================
# Function 7
# ============================================================================

plot_book_focused <- function(sentiment_data) {
  cleaned_data <- sentiment_data |>
    standardize_resolution_labels("short") |>
    mutate(
      lexicon_resolution = paste(lexicon, resolution_clean, sep = " - ")
    ) |>
    arrange(block_size, lexicon) |>
    mutate(lexicon_resolution = fct_inorder(lexicon_resolution))

  cleaned_data |>
    ggplot(aes(x = normalized_progress, y = sentiment,
               color = lexicon_resolution)) +
    geom_line(
      alpha = GEOM_LINE_ONLY$alpha,
      linewidth = GEOM_LINE_ONLY$linewidth
    ) +
    facet_wrap(~book, scales = "free_y", ncol = 2) +
    scale_color_viridis_d(option = SENTIMENT_PALETTE, end = 0.7) +
    scale_x_continuous(labels = percent_format()) +
    labs(
      title = "Sentiment Analysis: All Combinations by Book",
      subtitle = "Each line = lexicon-resolution combination",
      x = "Narrative Progress (%)",
      y = "Net Sentiment Score",
      color = "Lexicon - Resolution",
      caption = DATA_CAPTION
    ) +
    sentiment_theme +
    guides(color = guide_legend(ncol = 4, override.aes = list(linewidth = 1)))
}

# ============================================================================
# Function 8
# ============================================================================

get_lexicon_data <- function(lexicon,
                             book_decade = NULL,
                             historical_path = "../data/socialsent_historical_lexicons") {

  if (lexicon == "historical") {
    if (is.null(book_decade) || !is.character(book_decade)) {
      stop("book_decade is required as character value for historical lexicon")
    }
    load_socialsent_lexicon(book_decade, historical_path)
  } else if (lexicon %in% c("bing", "afinn", "nrc", "loughran")) {
    tidytext::get_sentiments(lexicon)
  } else {
    stop("lexicon must be one of: bing, afinn, nrc, loughran, historical")
  }
}

# ============================================================================
# Function 9
# ============================================================================

plot_historical_differences <- function(sentiment_data) {
  historical_baseline <- sentiment_data |>
    filter(lexicon == "Historical") |>
    select(
      book, block_size, index,
      historical_sentiment = sentiment, normalized_progress
    )

  differences <- sentiment_data |>
    filter(lexicon != "Historical") |>
    left_join(
      historical_baseline,
      by = c("book", "block_size", "index", "normalized_progress")
    ) |>
    mutate(sentiment_difference = sentiment - historical_sentiment) |>
    filter(!is.na(sentiment_difference))

  cleaned_differences <- differences |>
    standardize_resolution_labels("long")

  cleaned_differences |>
    ggplot(aes(x = normalized_progress, y = sentiment_difference,
               color = lexicon)) +
    geom_line(
      alpha = GEOM_LINE_RAW$alpha,
      linewidth = GEOM_LINE_RAW$linewidth
    ) +
    geom_smooth(
      se = GEOM_SMOOTH_STYLE$se,
      linewidth = GEOM_SMOOTH_STYLE$linewidth,
      alpha = GEOM_SMOOTH_STYLE$alpha
    ) +
    geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5) +
    facet_grid(resolution_clean ~ book, scales = "free_y") +
    scale_color_viridis_d(option = SENTIMENT_PALETTE, end = 0.7) +
    scale_x_continuous(labels = percent_format()) +
    labs(
      title = paste(
        "Sentiment Differences:",
        "Modern Lexicons vs. Historical SocialSent"
      ),
      subtitle = paste(
        "Positive = modern more positive,",
        "negative = historical more positive"
      ),
      x = "Narrative Progress (%)",
      y = "Sentiment Difference (Modern - Historical)",
      color = "Modern Lexicon",
      caption = DATA_CAPTION
    ) +
    sentiment_theme
}

# ============================================================================
# Function 10
# ============================================================================

calculate_sentiment_resolution <-
  function(data,
           block_size,
           resolution_name,
           lexicon = "bing",
           book_metadata = NULL,
           historical_path = "../data/socialsent_historical_lexicons") {

    valid_lexicons <- c("bing", "afinn", "nrc", "loughran", "historical")
    if (!lexicon %in% valid_lexicons) {
      stop("lexicon must be one of: ", paste(valid_lexicons, collapse = ", "))
    }

    if (lexicon == "historical") {
      if (is.null(book_metadata)) {
        stop(paste(
          "book_metadata is required for historical lexicon.",
          "Must be a data frame with 'book' and 'decade'",
          "(or 'socialsent_decade') columns."
        ))
      }

      results <- unique(data$book) |>
        map(\(book_name) {
          book_data <- data |> filter(book == book_name)

          if ("decade" %in% names(book_metadata)) {
            specific_decade <- book_metadata |>
              filter(book == book_name) |>
              pull(decade)
          } else if ("socialsent_decade" %in% names(book_metadata)) {
            specific_decade <- book_metadata |>
              filter(book == book_name) |>
              pull(socialsent_decade)
          } else {
            stop(paste(
              "book_metadata must contain either 'decade' or",
              "'socialsent_decade' column"
            ))
          }

          if (length(specific_decade) == 0) {
            stop("Book '", book_name, "' not found in book_metadata")
          }

          lexicon_data <- get_lexicon_data(
            lexicon,
            specific_decade[1],
            historical_path
          )

          calculate_sentiment_scores(
            book_data, lexicon_data,
            lexicon, block_size
          ) |>
            mutate(book = book_name, decade_used = specific_decade[1])
        }) |>
        list_rbind()

    } else {
      lexicon_data <- get_lexicon_data(lexicon)

      results <- data |>
        group_by(book) |>
        group_modify(\(x, y) calculate_sentiment_scores(
          x, lexicon_data, lexicon, block_size
        )) |>
        ungroup()
    }

    results |>
      mutate(
        resolution = resolution_name,
        block_size = block_size,
        lexicon = str_to_title(lexicon)
      ) |>
      group_by(book) |>
      mutate(normalized_progress = index / max(index)) |>
      ungroup()
  }

# ============================================================================
# Function 11
# ============================================================================

plot_lexicon_comparison <- function(sentiment_data) {
  cleaned_data <- sentiment_data |>
    standardize_resolution_labels("long")

  cleaned_data |>
    ggplot(aes(x = normalized_progress, y = sentiment,
               color = resolution_clean)) +
    geom_line(
      alpha = GEOM_LINE_RAW$alpha,
      linewidth = GEOM_LINE_RAW$linewidth
    ) +
    geom_smooth(
      se = GEOM_SMOOTH_STYLE$se,
      linewidth = GEOM_SMOOTH_STYLE$linewidth,
      alpha = GEOM_SMOOTH_STYLE$alpha
    ) +
    facet_grid(lexicon ~ book, scales = "free_y") +
    scale_color_viridis_d(option = SENTIMENT_PALETTE, end = 0.7) +
    scale_x_continuous(labels = percent_format()) +
    labs(
      title = "Sentiment Analysis: Lexicon Comparison Across Resolutions",
      subtitle = "Each row = lexicon, each column = book, lines = resolution",
      x = "Narrative Progress (%)",
      y = "Net Sentiment Score",
      color = "Resolution",
      caption = DATA_CAPTION
    ) +
    sentiment_theme
}


# ============================================================================
# Functions 12a and b
# ============================================================================

standardize_lexicon_labels <- function(data) {
  data |>
    mutate(
      lexicon_clean = case_when(
        str_to_lower(lexicon) == "bing" ~ "Bing (Binary)",
        str_to_lower(lexicon) == "afinn" ~ "AFINN (Numeric)",
        str_to_lower(lexicon) == "historical" ~ "SocialSent (Historical)",
        TRUE ~ str_to_title(as.character(lexicon))
      )
    )
}

standardize_resolution_labels <- function(data, format = "long") {
  data |>
    mutate(
      block_size_num = as.numeric(as.character(block_size)),
      resolution_clean = case_when(
        block_size_num == 25 ~ if (format == "long") {
          "Fine (25 lines)"
        } else {
          "Fine (25)"
        },
        block_size_num == 50 ~ if (format == "long") {
          "Medium-Fine (50 lines)"
        } else {
          "Medium-Fine (50)"
        },
        block_size_num == 100 ~ if (format == "long") {
          "Medium (100 lines)"
        } else {
          "Medium (100)"
        },
        block_size_num == 500 ~ if (format == "long") {
          "Coarse (500 lines)"
        } else {
          "Coarse (500)"
        },
        TRUE ~ if (format == "long") {
          paste0("Size (", block_size_num, " lines)")
        } else {
          paste0("Size (", block_size_num, ")")
        }
      ),
      resolution_clean = factor(
        resolution_clean,
        levels = if (format == "long") {
          c("Fine (25 lines)", "Medium-Fine (50 lines)",
            "Medium (100 lines)", "Coarse (500 lines)")
        } else {
          c("Fine (25)", "Medium-Fine (50)", "Medium (100)", "Coarse (500)")
        }
      )
    ) |>
    select(-block_size_num)
}
