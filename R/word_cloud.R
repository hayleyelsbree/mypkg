#' Create a word cloud from a text column
#'
#' @param df A data frame containing a column of text.
#' @param column A string giving the name of the text column in `df`.
#' @return Draws a word cloud (called for its side effect).
#' @importFrom stopwords stopwords
#' @export
#' @examples
#' word_cloud(ds_salaries, "job_title")
word_cloud <- function(df, column)
{
  pal <- RColorBrewer::brewer.pal(8, "Dark2")
  df |> tidytext::unnest_tokens(input = !!rlang::sym(column), output = word) |>
    dplyr::anti_join(tidytext::get_stopwords(), by = "word") |>
    dplyr::count(word, sort = TRUE) |>
    with(wordcloud::wordcloud(word, n, random.order = FALSE, max.words = 50, colors = pal))
}
