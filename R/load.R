#' Load biological data.
#'
#' Load and wrangle biological data from the database.
#'
#' @template param-db
#' @template param-groups
#' @template param-year_start
#' @param rep_year_start Year indicating the start of representative samples.
#'   Default 2014.
#' @template param-quiet
#' @importFrom Rdpack reprompt
#' @importFrom SpawnIndex load_area_data
#' @importFrom dplyr %>% distinct select mutate left_join group_by summarise
#' @importFrom dplyr ungroup filter rename n bind_rows arrange n_distinct
#' @importFrom tibble tibble as_tibble
#' @importFrom DBI dbConnect dbGetQuery dbDisconnect
#' @importFrom odbc odbc
#' @importFrom lubridate date
#' @importFrom tidyselect all_of
#' @return Tibble with biological data (e.g., length, weight, age, sex)
#'   including spatial and temporal information.
#' @family loaders
#' @export
#' @examples
#' \dontrun{
#' library(SpawnIndex)
#' library(DBI)
#' data(pars)
#' data(codes_group)
#' data(database_info)
#' database_info$conn <- list(
#'   driver = "Microsoft Access Driver (*.mdb, *.accdb)",
#'   location = system.file("extdata", package = "SpawnIndex"),
#'   name = "HerringSpawn.mdb"
#' )
#' bio_raw <- load_bio()
#' }
load_bio <- function(
    db = database_info,
    groups = codes_group,
    year_start = SpawnIndex::pars$years$assess,
    rep_year_start = 2014,
    quiet = FALSE) {
  # Local or SQL
  is_local <- "HerringSpawn.mdb" %in% unlist(db$conn)
  # Progress message
  if (!quiet) cat("Loading biological data... ")
  # If local connection
  if (is_local) {
    # Establish database connection
    cnn <- dbConnect(
      odbc::odbc(), Driver = db$conn$driver,
      Dbq = file.path(db$conn$location, db$conn$name)
    )
    # SQL query: samples
    sql_samples <- paste(
      "SELECT", paste(db$bio$columns$sample, collapse = ", "),
      "FROM", paste(db$bio$tables$samples, sep = ".")
    )
    # SQL query: fish
    sql_fish <- paste(
      "SELECT", paste(db$bio$columns$fish, collapse = ", "),
      "FROM", paste(db$bio$tables$fish, sep = ".")
    )
  } else { # End if local, otherwise
    # Establish database connection
    cnn <- dbConnect(
      odbc::odbc(), driver = db$conn$driver, server = db$conn$server,
      database = db$conn$database, uid = db$conn$uid, pwd = db$conn$pwd
    )
    # SQL query: samples
    sql_samples <- paste(
      "SELECT", paste(db$bio$columns$sample, collapse = ", "),
      "FROM", paste(db$bio$schema, db$bio$tables$samples, sep = ".")
    )
    # SQL query: fish
    sql_fish <- paste(
      "SELECT", paste(db$bio$columns$fish, collapse = ", "),
      "FROM", paste(db$bio$schema, db$bio$tables$fish, sep = ".")
    )
  } # End if not local
  # Wrangle areas
  areas <- load_area_data(
    db = db, reg = "All", groups = groups, quiet = TRUE
  ) %>%
    tibble() %>%
    select(
      SAR, Region, RegionName, StatArea, Group, Section, LocationCode,
      LocationName
    ) %>%
    distinct()
  # Access the sample worksheet
  sample_dat <- dbGetQuery(conn = cnn, statement = sql_samples)
  # Error if data was not fetched
  if (!is.data.frame(sample_dat)) {
    stop("Data not available: sample_dat")
  }
  # Extract relevant sample data
  samples <- sample_dat %>%
    rename(
      LocationCode = loc_code, Longitude = Set_Longitude,
      Latitude = Set_Latitude, Sample = isamp, Month = month,
      Representative = Representative_Set, SourceCode = source_code,
      GearCode = gear_code
    ) %>%
    mutate(
      Year = season_to_year(season)
    ) %>%
    select(
      Year, Month, Sample, Representative, LocationCode, Longitude, Latitude,
      SourceCode, GearCode
    ) %>%
    as_tibble()
  # Access the fish worksheet
  fish_dat <- dbGetQuery(conn = cnn, statement = sql_fish)
  # Error if data was not fetched
  if (!is.data.frame(fish_dat)) {
    stop("Data not available: fish")
  }
  # Wrangle biosamples
  fish <- fish_dat %>%
    rename(
      Sample = isamp, Fish = fish, Length = len, Weight = wgt, Sex = sex_alpha,
      MaturityCode = mat_code, Age = age, DualAge = dual_age,
      GonadLength = gonad_len, GonadWeight = gonad_wgt
    ) %>%
    mutate(Year = season_to_year(season)) %>%
    select(
      Year, Sample, Fish, Length, Weight, Sex, MaturityCode, Age, DualAge,
      GonadLength, GonadWeight
    ) %>%
    as_tibble()
  # Combine the two tables (note that Sample re-starts at 1 each Year)
  fish_samples <- full_join(x = samples, y = fish, by = c("Year", "Sample"))
  # More wrangling: filter to region(s)
  raw <- fish_samples %>%
    left_join(y = areas, by = "LocationCode") %>%
    select(
      Year, Month, Region, StatArea, Group, Section, LocationCode,
      LocationName, Longitude, Latitude, Sample, Representative, SourceCode,
      GearCode, Fish, Length, Weight, Sex, MaturityCode, Age, DualAge,
      GonadLength, GonadWeight
    ) %>%
    arrange(
      Year, Month, Region, StatArea, Group, Section, LocationCode, Sample, Fish
    )
  # Determine period and choose representative samples
  res <- raw %>%
    mutate(
      # Default zero
      Period = 0,
      # Reduction and Food and bait
      Period = ifelse(
        GearCode == 29 & SourceCode %in% c(1, 6, 7),
        1,
        Period
      ),
      # Seine: include test seine with source %in% c(0, 5) else source == 0
      Period = ifelse(
        GearCode == 29 & SourceCode %in% c(0, 5),
        2,
        Period
      ),
      # SOK
      Period = ifelse(
        GearCode == 29 & SourceCode == 4 & Month %in% c(3, 4),
        2,
        Period
      ),
      # Gillnet: include test gillnet with source %in% c(0, 5) else source == 0
      Period = ifelse(
        GearCode == 19 & SourceCode == 0,
        3,
        Period
      ),
      # Nearshore (modern; WCVI only for now)
      Period = ifelse(
        SourceCode == 2 & GearCode == 1 & Region == "WCVI",
        5,
        Period
      )
    ) %>%
    filter(Period != 0, Year >= year_start) %>%
    # Keep all prior to rep_year_start and representative ones since then
    filter(Year < rep_year_start | Representative == 1) %>%
    select(-Representative)
  # Close the connection
  dbDisconnect(conn = cnn)
  # Update progress message
  if (!quiet) cat("done\n")
  # Return the data
  return(res)
} # End load_bio function

#' Load catch data.
#'
#' Load and wrangle catch data from the database.
#'
#' @template param-db
#' @template param-groups
#' @template param-conversions
#' @template param-year_start
#' @template param-quiet
#' @importFrom Rdpack reprompt
#' @importFrom SpawnIndex load_area_data sum_na
#' @importFrom dplyr %>% distinct select mutate left_join group_by summarise
#' @importFrom dplyr ungroup filter rename n bind_rows arrange
#' @importFrom tibble tibble
#' @importFrom DBI dbConnect dbGetQuery dbDisconnect
#' @importFrom odbc odbc
#' @importFrom lubridate date
#' @importFrom tidyselect all_of
#' @return Tibble with catch data including spatial and temporal information.
#'   Catch is in tonnes except for spawn on kelp (SOK) landings in pounds.
#' @family loaders
#' @export
#' @examples
#' \dontrun{
#' library(SpawnIndex)
#' library(DBI)
#' data(pars)
#' data(codes_group)
#' data(conv_factors)
#' data(database_info)
#' database_info$conn <- list(
#'   driver = "Microsoft Access Driver (*.mdb, *.accdb)",
#'   location = system.file("extdata", package = "SpawnIndex"),
#'   name = "HerringSpawn.mdb"
#' )
#' catch_raw <- load_catch()
#' }
load_catch <- function(
    db = database_info,
    groups = codes_group,
    conversions = conv_factors,
    year_start = SpawnIndex::pars$years$assess,
    quiet = FALSE) {
  # Local or SQL
  is_local <- "HerringSpawn.mdb" %in% unlist(db$conn)
  # Progress message
  if (!quiet) cat("Loading catch data... ")
  # If local connection
  if (is_local) {
    # Establish database connection
    cnn <- dbConnect(
      odbc::odbc(), Driver = db$conn$driver,
      Dbq = file.path(db$conn$location, db$conn$name)
    )
    # SQL query: tab catch
    sql_tab <- paste(
      "SELECT", paste(db$catch$columns$tab_catch, collapse = ", "),
      "FROM", paste(db$catch$tables$tab_catch, sep = ".")
    )
    # SQL query: hail catch
    sql_hail <- paste(
      "SELECT", paste(db$catch$columns$hail_catch, collapse = ", "),
      "FROM", paste(db$catch$tables$hail_catch, sep = ".")
    )
    # SQL query: SOK catch
    sql_sok <- paste(
      "SELECT", paste(db$catch$columns$sok_catch, collapse = ", "),
      "FROM", paste(db$catch$tables$sok_catch, sep = ".")
    )
  } else { # End if local, otherwise
    # Establish database connection
    cnn <- dbConnect(
      odbc::odbc(), driver = db$conn$driver, server = db$conn$server,
      database = db$conn$database, uid = db$conn$uid, pwd = db$conn$pwd
    )
    # SQL query: tab catch
    sql_tab <- paste(
      "SELECT", paste(db$catch$columns$tab_catch, collapse = ", "),
      "FROM", paste(db$catch$schema, db$catch$tables$tab_catch, sep = ".")
    )
    # SQL query: hail catch
    sql_hail <- paste(
      "SELECT", paste(db$catch$columns$hail_catch, collapse = ", "),
      "FROM", paste(db$catch$schema, db$catch$tables$hail_catch, sep = ".")
    )
    # SQL query: SOK catch
    sql_sok <- paste(
      "SELECT", paste(db$catch$columns$sok_catch, collapse = ", "),
      "FROM", paste(db$catch$schema, db$catch$tables$sok_catch, sep = ".")
    )
  } # End if not local
  # Wrangle areas
  areas <- load_area_data(
    db = db, reg = "All", groups = groups, quiet = TRUE
  ) %>%
    tibble() %>%
    select(
      SAR, Region, RegionName, StatArea, Group, Section, LocationCode,
      LocationName
    ) %>%
    distinct()
  # TODO 1/2: Add unknown sections; temporary, make this change in the database
  areas$SAR[areas$Section == "020"] <- 1
  areas$Region[areas$Section == "020"] <- "HG"
  areas$RegionName[areas$Section == "020"] <- "Haida Gwaii"
  areas$SAR[areas$Section == "060"] <- 3
  areas$Region[areas$Section == "060"] <- "CC"
  areas$RegionName[areas$Section == "060"] <- "Central Coast"
  areas$SAR[areas$Section == "080"] <- 3
  areas$Region[areas$Section == "080"] <- "CC"
  areas$RegionName[areas$Section == "080"] <- "Central Coast"
  # Access the tab catch worksheet
  tab_catch <- dbGetQuery(conn = cnn, statement = sql_tab)
  # Error if data was not fetched
  if (!is.data.frame(tab_catch)) {
    stop("Data not available: tab_catch")
  }
  # Wrangle catch
  tab_catch <- tab_catch %>%
    mutate(
      Year = season_to_year(Season), Source = rep("Tab", times = n()),
      Date = date(Date)
    ) %>%
    left_join(y = areas, by = "LocationCode") %>%
    group_by(Year, Source, Section, GearCode, DisposalCode, Date) %>%
    summarise(Catch = sum_na(Catch)) %>%
    ungroup()
  # Access the hail worksheet
  hail_catch <- dbGetQuery(conn = cnn, statement = sql_hail)
  # Error if data was not fetched
  if (!is.data.frame(hail_catch)) {
    stop("Data not available: hail_catch")
  }
  # Wrangle hail catch
  hail_catch <- hail_catch %>%
    mutate(Section = formatC(Section, width = 3, format = "d", flag = "0")) %>%
    filter(Active == 1) %>%
    mutate(
      Year = season_to_year(Season), Catch = CatchTons * conversions$st2t,
      Source = rep("Hail", times = n()), Date = as.Date(NA)
    ) %>%
    group_by(Year, Source, Section, GearCode, DisposalCode, Date) %>%
    summarise(Catch = sum_na(Catch)) %>%
    ungroup()
  # Access the SOK worksheet
  sok_catch <- dbGetQuery(conn = cnn, statement = sql_sok)
  # Error if data was not fetched
  if (!is.data.frame(sok_catch)) {
    stop("Data not available: sok_catch")
  }
  # Wrangle SOK catch
  sok_catch <- sok_catch %>%
    mutate(
      Year = season_to_year(Season), Source = rep("SOK", times = n()),
      Date = as.Date(NA),
      Section = formatC(Section, width = 3, format = "d", flag = "0")
    ) %>%
    rename(Catch = ProductLanded) %>%
    group_by(Year, Source, Section, GearCode, DisposalCode, Date) %>%
    summarise(Catch = sum_na(Catch)) %>%
    ungroup()
  # Combine the three tables
  all_catch <- bind_rows(tab_catch, hail_catch, sok_catch)
  # Smaller subset of area information
  areas_small <- areas %>%
    select(SAR, Region, RegionName, StatArea, Group, Section) %>%
    distinct()
  # Merge with area information and determine Period
  res <- all_catch %>%
    left_join(y = areas_small, by = "Section") %>%
    mutate(
      Period = 0,
      Period = ifelse(
        Source == "Tab" & DisposalCode %in% c(1, 3, 4, 5, 6),
        1, Period
      ),
      Period = ifelse(Source == "Hail" & DisposalCode %in% c(3, 6),
        1, Period
      ),
      # If include test catch, disposal %in% c(7, 8), else disposal == 8
      Period = ifelse(
        Source == "Tab" & DisposalCode %in% c(7, 8) &
          GearCode %in% c(29),
        2, Period
      ),
      # If include test catch, disposal %in% c(7, 8), else disposal == 8
      Period = ifelse(
        Source == "Tab" & DisposalCode %in% c(7, 8) &
          GearCode %in% c(19),
        3, Period
      ),
      Period = ifelse(Source == "SOK", 4, Period)
    ) %>%
    filter(Period != 0, Year >= year_start) %>%
    select(
      Year, Period, Region, StatArea, Group, Section, GearCode, DisposalCode,
      Source, Date, Catch
    ) %>%
    arrange(
      Year, Period, Region, StatArea, Group, Section, GearCode, DisposalCode,
      Date
    )
  # TODO 2/2: Remove non-SOK catch in unknown sections; change in the database
  res <- res %>%
    filter(!(Period %in% 1:3 & Section %in% c("020", "060", "080")))
  # Close the connection
  dbDisconnect(conn = cnn)
  # Update progress message
  if (!quiet) cat("done\n")
  # Return the data
  return(res)
} # End load_catch function

#' Load spawn index data.
#'
#' Load and wrangle spawn index data from the database.
#'
#' @template param-db
#' @template param-groups
#' @template param-conversions
#' @template param-year_start
#' @template param-quiet
#' @importFrom Rdpack reprompt
#' @importFrom SpawnIndex load_area_data
#' @importFrom dplyr %>% distinct select mutate left_join group_by summarise
#' @importFrom dplyr ungroup filter rename n bind_rows arrange
#' @importFrom tibble tibble
#' @importFrom DBI dbConnect dbGetQuery dbDisconnect
#' @importFrom odbc odbc
#' @importFrom lubridate date year yday
#' @importFrom sf st_as_sf
#' @importFrom tidyselect all_of
#' @return Tibble with spawn index data including spatial and temporal
#'   information. Spawn is in tonnes for surface (SurfSI), Macrocystis
#'   (MacroSI), and understory (UnderSI) data.
#' @family loaders
#' @export
#' @examples
#' library(SpawnIndex)
#' library(DBI)
#' data(pars)
#' data(codes_group)
#' data(conv_factors)
#' data(database_info)
#' database_info$conn <- list(
#'   driver = "Microsoft Access Driver (*.mdb, *.accdb)",
#'   location = system.file("extdata", package = "SpawnIndex"),
#'   name = "HerringSpawn.mdb"
#' )
#' spawn_raw <- load_spawn()
load_spawn <- function(
    db = database_info,
    groups = codes_group,
    conversions = conv_factors,
    year_start = SpawnIndex::pars$years$assess,
    quiet = FALSE) {
  # Progress message
  if (!quiet) cat("Loading and calculating spawn index data:")
  # Wrangle areas
  areas <- load_area_data(db = db, reg = "All", groups = groups, quiet = quiet)
  # Load median widths to correct surface spawns
  bar_width <- load_width(db = db, areas = areas, quiet = quiet)
  # Fecundity conversion factor
  ECF <- eggs_to_sb()
  # Progress message
  if (!quiet) cat("\n\tsurface...\n")
  # Access and calculate surface spawn
  surface <- calc_surf_index(
    db = db, areas = areas, widths = bar_width,
    years = year_start:year(Sys.time()), quiet = quiet
  )
  # Progress message
  if (!quiet) cat("\tmacrocystis...\n")
  # Access and calculate macrocystis spawn
  macrocystis <- calc_macro_index(
    db = db, areas = areas, years = year_start:year(Sys.time()), quiet = quiet
  )
  # Progress message
  if (!quiet) cat("\tunderstory...\n")
  # Access and calculate understory spawn
  understory <- calc_under_index(
    db = db, areas = areas, years = year_start:year(Sys.time()), quiet = quiet
  )
  # Update progress message
  if (!quiet) cat("\ttotal... ")
  # Load the all spawn data
  all_spawn <- load_all_spawn(
    db = db, areas = areas, years = year_start:year(Sys.time()),
    ft2m = conversions$ft2m, quiet = quiet
  )
  # Combine the spawn types (by spawn number)
  raw <- surface$biomass_spawn %>%
    full_join(y = macrocystis$biomass_spawn, by = c(
      "Year", "Region", "StatArea", "Section", "LocationCode", "SpawnNumber"
    )) %>%
    select(-Width) %>%
    full_join(y = understory$biomass_spawn, by = c(
      "Year", "Region", "StatArea", "Section", "LocationCode", "SpawnNumber"
    )) %>%
    full_join(y = all_spawn, by = c(
      "Year", "Region", "StatArea", "Section", "LocationCode", "SpawnNumber"
    )) %>%
    select(
      Year, Region, StatArea, Group, Section, LocationCode, LocationName,
      SpawnNumber, geometry, Start, End, Length, Width, Depth, Method,
      SurfLyrs, SurfSI, MacroLyrs, MacroSI, UnderLyrs, UnderSI
    ) %>%
    mutate(
      Year = as.integer(Year), StartDOY = yday(Start),
      EndDOY = yday(End), Decade = paste(Year %/% 10 * 10, "s", sep = "")
    ) %>%
    arrange(
      Year, Region, StatArea, Section, LocationCode, SpawnNumber, Start, End
    ) %>%
    st_as_sf()
  # Add a column to indicate the survey period
  res <- raw %>%
    mutate(
      Survey = ifelse(Year < pars$years$dive, "Surface", "Dive"),
      Survey = factor(Survey, levels = c("Surface", "Dive"))
    ) %>%
    filter(Year >= year_start)
  # Update progress message
  if (!quiet) cat("done\n")
  # Return the data
  return(res)
} # End load_spawn function
