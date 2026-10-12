library(tidyverse)
# library(dplyr)
library(rvest)
library(polite)
library(lubridate)

getwd()
setwd("Documents/github/stihiru/")

# create polite session
session <- bow("http://stihi.ru", user_agent = "Mozilla/5.0")

# ========================================
# I .Get max id for a given day : one year
# ========================================

# Loop through 12 months
get_month_day_ids <- function(year) {
  
  results <- data.frame()
  
  for (month in 2:12) {
    # add 0 for 2-> "02" etc (but 11-> "11")
    month_padded <- sprintf("%02d", month)
    
    # get number of days in this month
    num_days <- days_in_month(as.Date(paste0(year, "-", month, "-01")))
    
    message(sprintf("\n[%s] Processing %s-%s (%d days)",
                    Sys.time(), year, month_padded, num_days))
    
    
    ## go through each day to count poems
    for (day in 1:num_days) {
      
      tryCatch({
        
        url <- paste0("/poems/list.html?topic=all&year=", 
                      year, "&month=", month_padded, "&day=", day)
        
        html <- session %>% 
          nod(url) %>% 
          scrape()
        
        text <- html %>% html_text2()
        
        # extract max id
        match <- stringr::str_extract(text,
                                      "Произведения в обратном порядке с (\\d+)")
        
        max_id <- stringr::str_replace(match, "^.*?(\\d+)", "\\1")
        
        # attach to df if not na
        if (!is.na(max_id)) {
          results <- bind_rows(results,
                               data.frame(
                                 year = year,
                                 month = as.numeric(month_padded),
                                 day = day,
                                 max_id = as.numeric(max_id),
                                 stringsAsFactors = FALSE
                               ))
          message(sprintf("   %s-%s-%s: max_id = %s",
                          year, month_padded, day, max_id))
        } else {
          
          # attach as NA
          results <- bind_rows(results,
                               data.frame(
                                 year = year,
                                 month = as.numeric(month_padded),
                                 day = day,
                                 max_id = NA,
                                 stringsAsFactors = FALSE
                                 ))
          
          message(sprintf("    %s-%s-%s: NO POEMS?",
                          year, month_padded, day))
        }
        
      }, error = function(e) {
        message(sprintf("   ERROR %s-%s-%s: %s",
                        year, month_padded, day, e$message))
      })
    }
  }
  return(results)
}

### run for all years
totals <- data.frame()

start <- Sys.time()
for (year in 2013:2025) {
  y_res <- data.frame()
  y_res <- get_month_day_ids(year)
  totals <- bind_rows(totals, y_res)
}

write_csv(totals, file = "data/n_poems.csv")

cat(paste0("Started on ", start, "\nEnded on ", Sys.time(),
        "\nTotal time: ", (Sys.time()-start)))

#### quick overview
library(scales)
library(ggrepel)

totals <- read.csv("data/n_poems.csv")

glimpse(totals)

mins <- totals %>% 
  mutate(date = as.Date(paste0(year, "-", month, "-", day))) %>% 
  slice_min(max_id, n = 10)

maxs <- totals %>% 
  mutate(date = as.Date(paste0(year, "-", month, "-", day))) %>% 
  slice_max(max_id, n = 10)

totals %>% 
  mutate(date = as.Date(paste0(year, "-", month, "-", day))) %>% 
  arrange(date) %>% 
  ggplot(aes(x = date, y = max_id)) + 
  
  geom_vline(xintercept = seq(
    from = as.Date("2013-01-01"),
    to = as.Date("2025-12-01"),
    by = "1 month"
  ),
  color = "grey85",
  linewidth = 0.3) + 
  
  geom_vline(xintercept = seq(
    from = as.Date("2013-01-01"),
    to = as.Date("2025-12-01"),
    by = "1 year"
  ),
  color = "grey60", alpha = 0.5,
  linewidth = 1, lty = 5) + 
  
  geom_line() + 
  
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  theme_minimal() + 
  
  geom_point(data = mins, color = "lightpink", size = 2) + 
  geom_text_repel(data = mins, 
                  aes(label = paste(date, "\n", max_id)),
                  size = 3,
                  colour = "darkred") + 
  
  geom_point(data = maxs, color = "lightblue", size = 2) + 
  geom_text_repel(data = maxs,
                  aes(label = paste(date, "\n", max_id)),
                  size = 3,
                  colour = "darkblue") + 
  labs(title = "Number of poems on stihi.ru",
       subtitle = "By daily max id")

sum(totals$max_id)

totals %>% 
  summarise(mean_n = mean(max_id), 
            .by = "year")


totals %>% 
  summarise(mean_monthly = mean(max_id),
            .by = c(year, month)) %>% 
  mutate(date = paste0(year, "-", month)) %>% 
  arrange(-desc(month)) %>% 
  arrange(-desc(year)) %>% 
  ggplot(aes(x = date, y = mean_monthly)) + 
  geom_point()


################################################################
# Text scraping 
################################################################

session <- bow("https://stihi.ru", user_agent = "Mozilla/5.0")

# one poem to df scrape
scrape_poem <- function(poem_id, year, month, day, session) {
  tryCatch({
    url <- paste0("/", year, "/", sprintf("%02d", month), 
                  "/", sprintf("%02d", day), "/", poem_id)
    html <- session %>% nod(url) %>% scrape()
    # html <- read_html(response, encoding = "CP1251")
    
    data.frame(
      id = poem_id,
      year = year,
      month = month,
      day = day,
      
      title = html %>% html_element("h1") %>% html_text() %||% NA,
      author = html %>% html_element(".titleauthor a") %>% html_text() %||% NA,
      author_link = html %>% html_element(".titleauthor a") %>% html_attr("href") %||% NA,
      text = html %>% html_element(".text") %>% html_text2() %||% NA,
      stringsAsFactors = FALSE
    )
  }, error = function(e) {
    message(paste("Error poem", poem_id, ":", e$message))
    return(NULL)
  })
}

x <- scrape_poem(12291, 2013, 1, 15, session = session)
x

###################################
########## scraping loop ##########
###################################

scrape_sample_vectorized <- function(totals, poems_per_day = 5, 
                                     output_file = "data/sampled_poems.csv",
                                     checkpoint_days = 50) {
  
  start <- Sys.time()
  message(paste("Started scraping: "), start)
  
  session <- bow("https://stihi.ru", user_agent = "Mozilla/5.0")
  all_results <- data.frame()
  
  total_days <- nrow(totals)

    for (i in 1:total_days) {
      year <- totals$year[i]
      month <- totals$month[i]
      day <- totals$day[i]
      max_id <- totals$max_id[i]
      
      # sample random poems of this day
      random_set <- sample(1:max_id, size = min(poems_per_day, max_id))
      
      # vectorised scraping from this day
      day_poems <- purrr::map_df(
        random_set,
        ~scrape_poem(.x, year, month, day, session),
        progress = FALSE
      )
      
      # append to results df
      all_results <- bind_rows(all_results, day_poems)
      
      # progress message
      if (i %% 50 == 0) {
        message(sprintf("[%s] Day %d-%d: %d poems scraped total",
                        Sys.time(), i, total_days, nrow(all_results)))
      }
      
      # save progress each 100 days
      if (i %% checkpoint_days == 0) {
        write.csv(all_results, output_file, row.names = FALSE)
        }
      }
    # final save after all days processed
    write.csv(all_results, output_file, row.names = FALSE)
    
    end <- Sys.time()
    
    message(paste("Ended scraping: "), end)
    message(paste("Total time: ", end - start))
    
    return(all_results)
    
}

# NB UPD FILENAME!

full_scrape <- scrape_sample_vectorized(
  totals = totals,
  poems_per_day = 10,
  ################## output_file = "data/large/raw/stihiru_3.csv",
  checkpoint_days = 100
)  

