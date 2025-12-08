library(rvest)
library(dplyr)
library(httr)
library(stringr)

## Opg. 1.1

## Første side
startlink <- "https://www.bilbasen.dk/brugt/bil/mercedes/ms-e-klasse?includeengroscvr=true&includeleasing=false&pagesize=100"

# Samme headers genbruges
std_headers <- add_headers(
  "User-Agent" = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/142.0.0.0 Safari/537.36",
  "Cookie" = 'GdprConsent-Custom=eyJ2ZW5kb3JJZHMiOnt9fQ==; _cmp_analytics=0; _cmp_personalisation=0; _cmp_marketing=0; _cmp_advertising=0; bbsession=id=2e9ffa10-f707-4f02-a051-01a3b6d1598d; consentUUID=8ffcb244-b354-492b-9fc0-cf574921de1b_47_49_50; consentDate=2025-11-17T07:47:34.716Z; GdprConsent={"version":"IAB TCF 2.0","consentString":"CQbB_cAQbB_cAAGABBENCCFgAAAAAAAAAAZQAAAAAAAA.YAAAAAAAAAAA"}; bbtracker=id=8e5fe7c8-c6c6-4537-affe-253034c06de1; __eoi=ID=f43ab5922e642a8a:T=1763365654:RT=1763367050:S=AA-AfjagrlFlxB3-cqO3mtc0WVpq; _pulse2data=ad23e785-2b09-4d94-89ae-6d8ae3def12d%2Cv%2C%2C1763971989000%2CeyJpc3N1ZWRBdCI6IjIwMjUtMDgtMjRUMTI6Mjc6NDhaIiwiZW5jIjoiQTEyOENCQy1IUzI1NiIsInJlSXNzdWVkQXQiOiIyMDI1LTExLTE3VDA4OjEzOjA5WiIsImFsZyI6ImRpciIsImtpZCI6IjMifQ..Kx8bCr_P4EhoyvwKgdjfhQ.vj5A5iQVs2_E3gZrPyerVwlBRt3xCS7Reu-tv6mgMwaQtLP2nNV4G_Kn51-L-f03YYtZPrvT3JpFx_RPPDy0VPtoL9wQmJIutOnYW5U1AnjY6Ed0IYb_ikFmGx3U3cJwsH_NlcRqBQ1qKrMwPUu82FPxA_xhiDpyGZOShJ5oxwdWM4THf9FQGEHRCwVqbWHy8HOGure2isO048cF7QdzXA.Nf8uHPj0cc_tDxsHx5T9uQ%2C%2C0%2Ctrue%2C%2C; _pulsesession=%5B%22sdrn%3Aschibsted%3Asession%3A89f0631d-3275-4659-be41-a98e6a6e1737%22%2C1763365611572%2C1763367290133%5D'
)

rawres <- GET(url = startlink, std_headers)
rawres$status_code
rawcontent <- httr::content(rawres, as = "text")

# HTML
page <- read_html(rawcontent)

# Bilkort på forsiden
carlist <- page %>% html_elements("article")

# tags på forsiden
ptag          <- ".Listing_price__6B3kE"
proptag       <- "[class^='Listing_properties']"
mmtag         <- "[class^='Listing_makeModel']"
dettag        <- "[class^='Listing_details']"
dettagogitem  <- "[class^='ListingDetails_listItem']"
desctag       <- "[class^='Listing_description']"
loctag        <- "[class^='Listing_location']"
linktag       <- "[class^='Listing_link']"

# Forhandler-tags (inde på bilsiden)
Seller_tag         <- "div[aria-label='bil sælger']"
Seller_address_tag <- "[data-e2e='seller-address']"
Seller_cvr_tag     <- "[class^='bas-MuiSellerInfoComponent-cvr']"

# dataframe til opsamling
cn <- c(
  "price","makemodel","details","properties","description",
  "location","link","carid","seller_name","seller_address","seller_cvr","scrapdate"
)

colldf <- data.frame(matrix(NA, nrow = 0, ncol = length(cn)),
                     stringsAsFactors = FALSE)
colnames(colldf) <- cn

for (car in carlist) {
  ## --- data fra listen (forsiden) ---
  price      <- car %>% html_element(ptag)    %>% html_text()
  props      <- car %>% html_element(proptag) %>% html_text()
  makemodel  <- car %>% html_element(mmtag)   %>% html_text()
  details    <- car %>% html_elements(dettagogitem) %>% 
    html_text() %>% paste0(collapse = "_")
  
  # rå salgstekst (kan være flere elementer)
  raw_description <- car %>% html_elements(desctag) %>% html_text()
  description <- paste(raw_description, collapse = " ")
  
  ## --- RENS BESKRIVELSE (Opgave 1.2) ---
  # 1) newline -> ". "
  description <- gsub("[\r\n]+", ". ", description)
  # 2) fjern alle “mærkelige” tegn – behold bogstaver (inkl. æøå), tal, punktum, komma og mellemrum
  description <- gsub("[^0-9A-Za-zÆØÅæøå., ]", " ", description)
  # 3) mange mellemrum -> ét mellemrum
  description <- gsub(" {2,}", " ", description)
  # 4) trim for og bag
  description <- trimws(description)
  
  location   <- car %>% html_elements(loctag) %>% html_text()
  link       <- car %>% html_element("a")     %>% html_attr("href")
  carid      <- link %>% str_extract("[0-9]{7}")
  
  ## --- hent sælgerdata inde på bilens egen side ---
  rawres_bil <- GET(link, std_headers)
  bilside    <- read_html(content(rawres_bil, as = "text"))
  
  seller_name <- bilside %>%
    html_elements(Seller_tag) %>%
    html_element("h2") %>%
    html_text(trim = TRUE)
  
  seller_address <- bilside %>%
    html_element(Seller_address_tag) %>%
    html_text(trim = TRUE)
  
  seller_cvr <- bilside %>%
    html_element(Seller_cvr_tag) %>%
    html_text(trim = TRUE)
  
  ## --- samlet række, navne matcher colldf ---
  tmpdf <- data.frame(
    price          = price,
    makemodel      = makemodel,
    details        = details,
    properties     = props,
    description    = description,
    location       = location,
    link           = link,
    carid          = carid,
    seller_name    = seller_name,
    seller_address = seller_address,
    seller_cvr     = seller_cvr,
    scrapdate      = Sys.time(),
    stringsAsFactors = FALSE
  )
  
  colldf <- rbind(colldf, tmpdf)
}

colldf

