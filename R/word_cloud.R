#' Count missing values in each column
#'
#' @param data A text column in a data frame.
#' @return A word cloud.
#' @export
#' @examples
#' word_cloud(imdb)

word_cloud <- function(df, column)
{
  pal <- RColorBrewer::brewer.pal(8, "Dark2")
  df |> tidytext::unnest_tokens(input = !!rlang::sym(column), output = word) |>
    dplyr::anti_join(tidytext::get_stopwords(), by = "word") |>
    dplyr::count(word, sort = TRUE) |>
    with(wordcloud::wordcloud(word, n, random.order = FALSE, max.words = 50, colors = pal))
}
