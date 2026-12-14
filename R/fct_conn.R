#' Connection to postgresql database
#'
#' @importFrom DBI dbConnect
#' @importFrom RPostgres Postgres
#' @param whether to connect to the dev or prod database. Defaults to "prod".
#' @return connection
#' @export
#'
#' @examples
#' db_connection <- db_con()
db_con <- function(type="prod"){
  if(type=="prod"){
    con <- DBI::dbConnect(RPostgres::Postgres(),
                          host = Sys.getenv("DBMAPDO_HOST"),
                          port = Sys.getenv("DBMAPDO_PORT"),
                          dbname = Sys.getenv("DBMAPDO_NAME"),
                          user      = Sys.getenv("DBMAPDO_USER"),
                          password  = Sys.getenv("DBMAPDO_PASS"))
  }
  if(type=="dev"){
    con <- DBI::dbConnect(RPostgres::Postgres(),
                          host = Sys.getenv("DBMAPDO_DEV_HOST"),
                          port = Sys.getenv("DBMAPDO_DEV_PORT"),
                          dbname = Sys.getenv("DBMAPDO_DEV_NAME"),
                          user      = Sys.getenv("DBMAPDO_DEV_USER"),
                          password  = Sys.getenv("DBMAPDO_DEV_PASS"))
  }
  return(con)
}
