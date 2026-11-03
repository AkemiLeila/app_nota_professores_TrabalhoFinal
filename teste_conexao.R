install.packages("rvest")
install.packages("httr")

library(rvest)
library(httr)
library(dplyr)
library(stringr)

# Professor's Lattes ID
id_lattes <- "9315014843913122"

# Permanent Lattes URL
link <- paste0(
  "https://lattes.cnpq.br/",
  id_lattes
)

# Read the HTML page
pagina <- read_html(link)

# Extract the page title
pagina %>%
  html_element("title") %>%
  html_text2()

# Extract all visible text
texto <- pagina %>%
  html_text2()

cat(texto)
# Inspect the HTML structure
pagina

pagina %>%
  html_element("title") %>%
  html_text2()

