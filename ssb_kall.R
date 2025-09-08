###############################
# Kode for hente ut 
# befolkningsfremskrivingstall
# fra SSB (tabell 13600)
###############################

library(magrittr)

options(encoding="UTF-8")

Sys.setenv(http_proxy="http://www-proxy.helsenord.no:8080")
Sys.setenv(https_proxy="http://www-proxy.helsenord.no:8080")


url <- "https://data.ssb.no/api/v0/no/table/13600"

meta <- PxWebApiData::ApiData(url, returnMetaData = TRUE)

for (i in meta) {
  if (i$code == "Region") {
    regioner <- data.frame(Region = i$values, regionText = i$valueText)
  }
  if (i$code == "Alder") {
    alder <- data.frame(values = i$values, valueText = i$valueText)
  }
  if (i$code == "Tid") {
    aarstall <- data.frame(values = i$values, valueText = i$valueText)
  }
  if (i$code == "ContentsCode") {
    content <- data.frame(values = i$values, valueText = i$valueText)
  }
}

rm(all_data)
for (i in aarstall$values) {
  befdata <- PxWebApiData::ApiData(url, ContentsCode = c("Personer",
                                                         "Personer1",
                                                         "Personer2"),
                                   Region = regioner$Region, Kjonn = c("1", "2"), Alder = alder$values, Tid = i)$dataset %>%
    dplyr::left_join(regioner, by = "Region") %>%
    dplyr::transmute(komnr = as.numeric(Region),
                     komnrNavn = regionText,
                     ermann = dplyr::case_when(Kjonn == "1" ~ 1,
                                              Kjonn == "2" ~ 0),
                     alder = dplyr::case_when(Alder == "105+" ~ 105,
                                              TRUE ~ as.numeric(Alder)),
                     aar = as.numeric(Tid),
                     innbyggere = value,
                     alternativ = dplyr::case_when(ContentsCode == "Personer" ~ 0,
                                                   ContentsCode == "Personer1" ~ -1,
                                                   ContentsCode == "Personer2" ~ 1)
                     ) %>%
    dplyr::filter(komnr > 100) 
  if (exists("all_data")) {
    all_data <- rbind(all_data, befdata)
  } else {
    all_data <- befdata
  }
}

unique(all_data$komnr)

write.table(all_data, file = paste0("beffremskriv_", format(Sys.Date(), "%Y"),".csv"), fileEncoding = "UTF-8", row.names = FALSE, dec = ".", sep = ";", quote = FALSE)


