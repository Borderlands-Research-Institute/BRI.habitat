#' Retrieve hobo units from the BRI Data Warehouse
#'
#' This is a convenience function to inventory all units in the database. The
#' function allows users to filter units by unit id, serial number, manufacturer,
#' project owner, year purchased, and model number.
#' The function returns one or more unit records in a data frame depending on the parameters provided.
#'
#' @param con The name of the formal PqConnection token from BRI_connect(). Defaults to 'con'.
#' @param hobo_id Numeric integer. The unique id of a unit. If specified, this argument supersedes all subsequent filters.
#' @param serial_number A character string indicating the unit serial number of interest. Remember to include the manufacturer code, like "MX", before the numeric serial number. This uses a LIKE statement to allow flexible pattern matching, but may return unexpected results. "MX2\%" will return records with serial numbers starting with "MX" and starting with "2". If specified, this argument supersedes all subsequent filters. This argument cannot be used with the hobo_id argument, as hobo_id will supersede this argument.
#' @param model_number A character string indicating a unit model number for which you would like to retrieve records. Default is NULL.
#' @param manufacturer A character string indicating a unit manufacturer for which you would like to retrieve records. The options are: "Onset" as of now. Default is NULL.
#' @param year_purchased Numeric integer of the year the unit(s) were purchased, filters between January 1 and December 31 of the given year. Default is NULL.
#' @param owner A character string indicating which project purchased the unit(s). Default is NULL.
#' @param limit Numeric integer. If given, specifies the maximum number of records to be returned. Default is NULL.
#' @param quiet Logical. If `FALSE` (default), it will print a message when it returns your unit information. If `TRUE`, it will silently return just the unit dataframe. This is a helper parameter for looping specifically.
#'
#' @returns Returns a dataframe of hobo unit records, corresponding to the constraints given by the user.
#' @export

  hab_getHobos <- function(con = con, hobo_id = NULL, serial_number = NULL,
                          model_number = NULL, manufacturer = NULL,
                          year_purchased = NULL, functioning = NULL,
                          owner = NULL, limit = NULL, quiet = FALSE){

    # Basic query
    query <- paste0('SELECT id AS hobo_id, serial_num, ',
                    'model_num, manufacturer, ',
                    'date_purchased, proj_owner ',
                    'FROM habitat.hobo_loggers ')

  # hobo_id argument - if provided, supersedes all subsequent filters
    if(!is.null(hobo_id)){
      if(grepl('WHERE', query)){
        query <- paste0(query, "AND id = '", hobo_id, "' ")
      } else {
        query <- paste0(query, "WHERE id = '", hobo_id, "' ")
      }
    } else {

    # serial_num argument - if provided, supersedes all subsequent filters
      if(!is.null(serial_number)){
        if(grepl('WHERE', query)){
          query <- paste0(query, "AND serial_num LIKE '", serial_number, "' ")
        } else {
          query <- paste0(query, "WHERE serial_num LIKE '", serial_number, "' ")
        }
      } else {

        # model_number argument
        if(!is.null(model_number)){
          if(grepl('WHERE', query)){
            query <- paste0(query, "AND model_num LIKE '", model_number, "' ")
          } else {
            query <- paste0(query, "WHERE model_num LIKE '", model_number, "' ")
          }
        }

        # manufacturer argument
        if(!is.null(manufacturer)){
          if(grepl('WHERE', query)){
            query <- paste0(query, "AND manufacturer = '", manufacturer, "' ")
          } else {
            query <- paste0(query, "WHERE manufacturer = '", manufacturer, "' ")
          }
        }

        # model_number argument
        if(!is.null(model_number)){
          if(grepl('WHERE', query)){
            query <- paste0(query, "AND model_num = '", model_number, "' ")
          } else {
            query <- paste0(query, "WHERE model_num = '", model_number, "' ")
          }
        }

        # owner argument
        if(!is.null(owner)){
          if(grepl('WHERE', query)){
            query <- paste0(query, "AND proj_owner LIKE '", owner, "' ")
          } else {
            query <- paste0(query, "WHERE proj_owner LIKE '", owner, "' ")
          }
        }

        if(!is.null(year_purchased)){
          if(grepl('WHERE', query)){
          query <- paste0(query, 'AND date_purchased >= \'', year_purchased,'-01-01',
                                '\' AND date_purchased <= \'', year_purchased,'-12-31','\' ')
          } else {
          query <- paste0(query, 'WHERE date_purchased >= \'', year_purchased,'-01-01',
                                '\' AND date_purchased <= \'', year_purchased,'-12-31','\' ')
          }
        }

        # Order results by serial_number
        query <- paste0(query, 'ORDER BY serial_num ')

        # limit argument
        if(!is.null(limit)){
          query <- paste0(query, 'LIMIT ', limit)
        }
      }
    }

    # Complete query and define output
    query <- paste0(query,';')

    if (!quiet) {  # If quiet is FALSE (default), then print the message
      cat(paste('Retrieving hobo unit data:', '\n', sep = '\n'))
    } # If quiet is TRUE, the cat() statement is skipped entirely
    res <- RPostgres::dbGetQuery(con, query)
    return(res)
  }


