## Opg. 2.1

install.packages("RMariaDB")
library(DBI)
library(RMariaDB)
library(dplyr)
library(lubridate)


## forbindelse
con <- dbConnect(MariaDB(),
                 host="localhost",
                 db="cars",
                 user="root",
                 password=Sys.getenv("localpw")
)

bildf=colldf
bildf$cartype=rownames(bildf)


#cardf=as.data.frame(matrix(nrow=0,ncol=15))

#colnames(cardf)=c("carid","price","makemodel","details","properties","description","location","link","seller_name","seller_address","seller_cvr","scrapdate","reg_year","km_km","km_per_l")

dbWriteTable(con, "scrapecars", bildf, overwrite=T)
#dbWriteTable(con, "rentcars", bildf, overwrite=T)
