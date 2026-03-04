library(tidyverse)
library(readxl)
library(vroom)
library(janitor)
library(REDCapR)
uri      <- Sys.getenv("REDCAP_URI",      "https://redcap.unsw.edu.au/api/")
token    <- Sys.getenv("REDCAP_TOKEN")
id_token <- Sys.getenv("REDCAP_ID_TOKEN")

if (token == "")    stop("REDCAP_TOKEN is not set. Add it to your .Renviron file.")
if (id_token == "") stop("REDCAP_ID_TOKEN is not set. Add it to your .Renviron file.")
redcap_data <- redcap_read(batch_size = 100L,
                    interbatch_delay = 0.5,
                    continue_on_error = FALSE, 
                    redcap_uri = uri, token = token, verbose = FALSE, 
                    config_options = NULL)$data
