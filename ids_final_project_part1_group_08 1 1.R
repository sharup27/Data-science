install.packages("rvest")
install.packages("httr")
install.packages("xml2")
install.packages("dplyr")
install.packages("stringr")


library(rvest)
library(httr)
library(xml2)
library(dplyr)
library(stringr)



categories <- list(
  "National" = "https://www.observerbd.com/menu/187",
  "International" = "https://www.observerbd.com/menu/186",
  "Sports" = "https://www.observerbd.com/menu/185",
  "Business" = "https://www.observerbd.com/menu/191",
  "Education" = "https://www.observerbd.com/menu/228"
)



get_article_links_bd <- function(base_url, max_links = 250, max_pages = 200) {
  article_links <- c()
  page_num <- 1
  while (length(article_links) < max_links && page_num <= max_pages) {
    cat("Fetching page:", page_num, "\n")
    url <- if (page_num == 1) base_url else paste0(base_url, "/page-", page_num)
    page <- tryCatch(read_html(url), error = function(e) NULL)
    if (is.null(page)) break
    links <- page %>%
      html_nodes("a") %>%
      html_attr("href") %>%
      unique()
    valid_links <- links[grepl("https://www.observerbd.com/[a-z-]+/[a-z0-9-]+$", links)]
    article_links <- unique(c(article_links, valid_links))
    page_num <- page_num + 1
    Sys.sleep(3)
  }
  return(head(article_links, max_links))
}


extract_news_details_bd <- function(url, category_name) {
  tryCatch({
    page <- read_html(url)
    title <- page %>%
      html_node("h1") %>%
      html_text(trim = TRUE)
    date <- page %>%
      html_node("time") %>%
      html_attr("datetime")
    description <- page %>%
      html_nodes("p") %>%
      html_text() %>%
      paste(collapse = " ") %>%
      str_squish()
    author <- page %>%
      html_node(".author-name") %>%
      html_text(trim = TRUE)
    return(data.frame(
      title = title,
      description = description,
      date = date,
      category = category_name,
      author = author,
      url = url,
      stringsAsFactors = FALSE
    ))
  }, error = function(e) {
    return(NULL)
  })
}


all_news <- data.frame()


for (category in names(categories)) {
  cat("\nProcessing category:", category, "\n")
  category_url <- categories[[category]]
  article_urls <- get_article_links_bd(category_url, max_links = 250, max_pages = 200)
  category_news <- list()
  count <- 0
  for (link in article_urls) {
    news_data <- extract_news_details_bd(link, category)
    if (!is.null(news_data)) {
      category_news[[length(category_news) + 1]] <- news_data
      count <- count + 1
      cat("Collected:", count, "articles for", category, "\n")
    }
    if (count >= 200) break
    Sys.sleep(3)
  }
  category_df <- do.call(rbind, category_news)
  all_news <- rbind(all_news, category_df)
}


cat("\nTotal articles collected:", nrow(all_news), "\n")


write.csv(all_news, "dataset1.csv", row.names = FALSE)
write.csv(all_news, "E:/AIUB COURSES/12th Semester/dataset1.csv", row.names = FALSE)


head(all_news)
