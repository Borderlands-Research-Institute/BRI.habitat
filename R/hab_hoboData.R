#' Retrieve hobo data from the BRI Data Warehouse
#'
#' This is a convenience function to retrieve logger records of hobo units in the database.
#' The function allows users to filter deployments by serial number, deployment date range,
#' ranch name(s), soil type, and student's first or last name.
#' The function returns one or more unit deployments in a data frame depending on the parameters provided.
#'
#' @param con The name of the formal PqConnection token from BRI_connect(). Defaults to 'con'.
#' @param serial_number A character string indicating the unit serial number of interest. Remember to include the manufacturer code, like "MX", before the numeric serial number. This uses a LIKE statement to allow flexible pattern matching, but may return unexpected results. "MX2\%" will return records with serial numbers starting with "MX" and starting with "2". If specified, this argument supersedes all subsequent filters.
#' @param ranch A character string indicating a property/properties or site(s) associated with a deployment event. Accepts 1 or a character string of multiple properties. Default is NULL.
#' @param student A character string indicating a student's first OR last name associated with a deployment event. This is built to only accept a first name or a last name, but not both. This uses a LIKE statement to allow flexible pattern matching, but may return unexpected results. Be sure to check whether the returned records are correct. Default is NULL.
#' @param soil_type A character string indiciating the soil type, currently either 'MZA Mimms' or 'MCA Mimms'.
#' @param dateRange A 2-element vector of bounding dates for which you want locations. The first element must be the start date and the second must be the end date, both as character strings in ISO 8601 format (YYYY-MM-DD). For example, c('YYYY-MM-DD','YYYY-MM-DD').
#' @param quiet Logical. If `FALSE` (default), it will print a message when it returns your deployment information. If `TRUE`, it will silently return just the deployment dataframe. This is a helper parameter for looping specifically.
#' @param limit A positive whole number giving the maximum number of records to return. Default is NULL (no limit).
#'
#' @returns Returns a dataframe of deployment records, corresponding to the constraints given by the user.
#' @export


  hab_hoboDat <- function(con = con, serial_number = NULL,
                          ranch = NULL, student = NULL,
                          soil_type = NULL, dateRange = NULL,
                          limit = NULL, quiet = FALSE){

    # # check if NO filters were provided
    # if(is.null(serial_number) && is.null(ranch) && is.null(student) &&
    #    is.null(soil_type)&& is.null(dateRange)) {
    #
    #   check <- getPass::getPass(paste('No filters specified. This will return ALL records.',
    #                                   'Are you sure you want to continue?', sep = '\n'))
    #   if(!check %in% c('Yes', 'yes', 'Y', 'y')) {
    #     cat('Aborting query...\n')
    #     return(NULL)
    #   }
    # }

    # basic query
    query <- paste0('SELECT ',
                    'd.id AS dep_id, l.serial_num, ',
                    'h.timestamp, ',
                    'h.svw, h.s_temp, h.pof, ',
                    'd.start_timestamp, d.end_timestamp, ',
                    # 's.soil_type, ',
                    'soil.compname AS soil_type, ',
                    # 'pt.name AS pasture, ',
                    'pt.system, ',
                    'r.ranch_name AS ranch, ',
                    'p.first_name || \' \' || p.last_name AS student ',
                    'FROM habitat.hobo_data h ',
                    'LEFT JOIN habitat.hobo_deployments d ',
                    'ON h.deployment_id = d.id ',
                    'LEFT JOIN habitat.hobo_loggers l ',
                    'ON d.logger_id = l.id ',
                    'LEFT JOIN habitat.hobo_sites s ',
                    'ON d.site_id = s.id ',
                    'LEFT JOIN stewardship.ranches r ',
                    'ON s.ranch_id = r.id ',

                    # pasture the site falls in
                    'LEFT JOIN LATERAL (',
                    'SELECT pt.system ',
                    'FROM stewardship.pastures pt ',
                    'WHERE pt.ranch_id = r.id ',
                    'AND ST_Intersects(pt.geometry, s.geometry) ',
                    'ORDER BY pt.id LIMIT 1) pt ON TRUE ',

                    # soil polygon the site falls in
                    'LEFT JOIN LATERAL (',
                    'SELECT sp.compname ',
                    'FROM public.ssurgo_soil_polygons sp ',
                    'WHERE ST_Intersects(sp.geometry, s.geometry) ',
                    'ORDER BY sp.mukey LIMIT 1) soil ON TRUE ',

                    'LEFT JOIN operations.project_associations AS a ',
                    'ON d.project_assn_id = a.id ',
                    'LEFT JOIN operations.bri_people AS p ',
                    'ON a.people_id = p.id ')

  # serial_num argument - if provided, supersedes all subsequent filters
    if(!is.null(serial_number)){
    query <- paste0(query, "WHERE l.serial_num LIKE '%", serial_number, "%'")
    } else {

      # build WHERE clauses
      where_clauses <- c()

      # ranch(es)
      # if(!is.null(ranch)) {
      #   where_clauses <- c(where_clauses, paste0("r.ranch_name LIKE '%", ranch, "%'"))
      # }
      # ranch(es): case-insensitive partial match, one or many names
      if (!is.null(ranch)) {
        ranch_list <- unique(trimws(ranch))
        ranch_list <- gsub("'", "''", ranch_list)          # escape single quotes
        ranch_likes <- paste0("r.ranch_name ILIKE '%", ranch_list, "%'")
        where_clauses <- c(where_clauses,
                           paste0("(", paste(ranch_likes, collapse = " OR "), ")"))
      }

      # student first or last name
      if(!is.null(student)) {
        where_clauses <- c(where_clauses, paste0("(p.first_name LIKE '%", student, "%' OR p.last_name LIKE '%", student, "%')"))
      }

      # dateRange (assumes c(start_date, end_date), as Date or "YYYY-MM-DD")
      if (!is.null(dateRange)) {
        start_date <- as.character(as.Date(dateRange[1]))
        end_date   <- as.character(as.Date(dateRange[2]))
        where_clauses <- c(where_clauses, paste0(
          "d.start_timestamp >= '", start_date, "'::date AND ",
          "d.end_timestamp < ('", end_date, "'::date + 1)"
        ))
      }

      # add WHERE clause if filters provided
      if(length(where_clauses) > 0) {
        query <- paste0(query, "WHERE ", paste(where_clauses, collapse = " AND "))
      }
    }

    query <- paste0(query, ' ORDER BY d.start_timestamp, d.id, h.timestamp')

    if (!is.null(limit)) {
      query <- paste0(query, ' LIMIT ', as.integer(limit))
    }

    query <- paste0(query, ';')

    if (!quiet) {  # If quiet is FALSE (default), then print the message
      cat(paste('Retrieving deployment data:', '\n', sep = '\n'))
    } # if quiet is TRUE, the cat() statement is skipped entirely - good for looping
    res <- RPostgres::dbGetQuery(con, query)

    # drop the pasture system column if no record has one
    if ("system" %in% names(res) && all(is.na(res$system))) {
      res$system <- NULL
    }

    return(res)

  }
