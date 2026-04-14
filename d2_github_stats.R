library(tidyverse)
library(tictoc)
library(collegebaseball)
library(furrr)
library(jsonlite)
library(googledrive)
library(arrow)
library(webdriver)

# Get the JSON content from the GitHub Environment Variable
secret_json <- Sys.getenv("GDRIVE_AUTH")

# Write it to a temporary file so googledrive can read it
t <- tempfile(fileext = ".json")
writeLines(secret_json, t)

# Authenticate
drive_auth(path = t)


drive_auth('diviibaseball@gmail.com')
rost <- readr::read_csv("https://raw.githubusercontent.com/robert-frey/d2files/refs/heads/main/d2_rosters_2026.csv")

#Sourceing
ncaa_statistics <- function(team_id, year = 2025, type = 'batting', situation = "all") {
  
  if (is.null(team_id)) {
    cli::cli_abort("Enter valid team_id")
  }
  if (is.null(year)) {
    cli::cli_abort("Enter valid year as a number (YYYY)")
  }
  if (is.null(type) || !(type %in% c("batting","pitching", "fielding"))) {
    cli::cli_abort("Enter valid type: 'batting', 'pitching','fielding'")
  }
  
  if (year < 2013) {
    stop('you must provide a year that is greater than or equal to 2013')
  }
  
  if (type == "batting") {
    
    type_id <- baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_season_ids.rds") |>
      dplyr::filter(.data$season == year) |>
      dplyr::select("batting_id")
    
    
    ses <- chromote::ChromoteSession$new()
    ses$Network$enable()
    
    ses$Network$setUserAgentOverride(
      userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"
    )
    
    url <- paste0("http://stats.ncaa.org/teams/",team_id,"/season_to_date_stats?year_stat_category_id=",type_id)
    
    Sys.sleep(sample(runif(50,min = 1, max = 2),1))
    
    ses$Page$navigate(url = url)
    Sys.sleep(sample(runif(25,min = 1, max = 2),1))
    
    doc <- ses$DOM$getDocument()
    Sys.sleep(sample(runif(75,min = 1, max = 2),1))
    html <- ses$DOM$getOuterHTML(nodeId = doc$root$nodeId)[["outerHTML"]]
    
    payload <-
      xml2::read_html(html)
    
    data_read <- payload
    
    data <- (data_read |>
               rvest::html_elements("table"))[[1]] |>
      rvest::html_table()
    
    df <- tibble::tibble(data)
    df$year <- year
    df$team_id <- team_id
    
    df <- df |> dplyr::mutate(Player = ifelse(Player == "",NA_character_,Player)) |>
      tidyr::fill(Player)
    
    if (!"RBI2out" %in% names(df)) {
      df$RBI2out <- NA
    }
    
    if('OPP DP' %in% names(df) == TRUE) {
      df <- df |>
        dplyr::rename(DP = "OPP DP")
    }
    
    if (!"B/T" %in% names(df)) {
      df$`B/T` <- NA
    }
    
    if (!"Ht" %in% names(df)) {
      df$Ht <- NA
    }
    
    if (!"IBB" %in% names(df)) {
      df$`IBB` <- NA
    }
    
    if (situation == "all") {
      suppressWarnings({
        df <- dplyr::mutate(df,`#` = as.numeric(`#`))
        df <- dplyr::filter(df,!is.na(`#`))
      }
      )
    } else {
      suppressWarnings({
        df <- dplyr::filter(df, `#` == situation)
        df <- dplyr::mutate(df,situation = `#`)
      }
      )
    }
    
    df <- df |>
      dplyr::left_join(baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_team_lookup.rds"), by = c("team_id" = "team_id", "year" = "year"))
    df <- df |>
      dplyr::select("year", "team_name", "conference", "division", tidyr::everything())
    
    df <- df |> dplyr::select(
      "year","team_name","conference","division","Jersey"=`#`,"Player",
      "Yr","Pos",
      "GP","GS","BA","OBPct","SlgPct","R","AB",
      "H","2B","3B","TB","HR","RBI","BB","HBP","SF","SH",
      "K","DP","CS","Picked","SB","IBB","RBI2out","Ht","B/T","team_id","conference_id")
    
    character_cols <- c("year", "team_name", "conference", "Jersey", "Player",
                        "Yr", "Pos")
    
    numeric_cols <- c("division", "GP", "GS", "BA", "OBPct", "SlgPct", "R", "AB",
                      "H", "2B", "3B", "TB", "HR", "RBI", "BB", "HBP", "SF", "SH",
                      "K", "DP", "CS", "Picked", "SB","IBB","RBI2out", "team_id", "conference_id")
    
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(character_cols), function(x){as.character(x)})
    )
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(numeric_cols), function(x){as.numeric(as.character(x))})
    )
    
  } else if (type == "pitching") {
    
    type_id <- baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_season_ids.rds") |>
      dplyr::filter(.data$season == year) |>
      dplyr::select("pitching_id")
    
    ses <- chromote::ChromoteSession$new()
    ses$Network$enable()
    
    ses$Network$setUserAgentOverride(
      userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"
    )
    
    url <- paste0("http://stats.ncaa.org/teams/",team_id,"/season_to_date_stats?year_stat_category_id=",type_id)
    
    Sys.sleep(sample(runif(50,min = 1, max = 2),1))
    
    ses$Page$navigate(url = url)
    Sys.sleep(sample(runif(25,min = 1, max = 2),1))
    
    doc <- ses$DOM$getDocument()
    Sys.sleep(sample(runif(75,min = 1, max = 2),1))
    html <- ses$DOM$getOuterHTML(nodeId = doc$root$nodeId)[["outerHTML"]]
    
    payload <-
      xml2::read_html(html)
    
    data_read <- payload
    
    data <- (data_read |>
               rvest::html_elements("table"))[[1]] |>
      rvest::html_table()
    
    df <- tibble::tibble(data)
    df$year <- year
    df$team_id <- team_id
    
    if (!"B/T" %in% names(df)) {
      df$`B/T` <- NA
    }
    
    if (!"Ht" %in% names(df)) {
      df$Ht <- NA
    }
    
    if (situation == "all") {
      suppressWarnings({
        df <- dplyr::mutate(df,`#` = as.numeric(`#`))
        df <- dplyr::filter(df,!is.na(`#`))
      }
      )
    } else {
      suppressWarnings({
        df <- dplyr::filter(df, `#` == situation)
        df <- dplyr::mutate(df,situation = `#`)
      }
      )
    }
    
    df <- df |>
      dplyr::left_join(baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_team_lookup.rds"), by = c("team_id" = "team_id", "year" = "year"))
    df <- df |>
      dplyr::select("year", "team_name", "conference", "division", tidyr::everything())
    
    df <- df |> dplyr::select(
      "year","team_name","conference","division","Jersey"="#","Player",
      "Yr","Pos","App","GS","ERA","IP","H","R",
      "ER","BB","SO","SHO","BF","P-OAB",
      "2B-A","3B-A","Bk","HR-A","WP","HB",
      "IBB","Inh Run","Inh Run Score",
      "SHA","SFA","Pitches","GO","FO","W","L",
      "SV","KL","Ht","B/T","team_id","conference_id")
    
    character_cols <- c("year", "team_name", "conference", "Jersey", "Player",
                        "Yr", "Pos","Ht","B/T")
    
    numeric_cols <- c("division",  "App", "GS", "ERA", "IP", "H", "R", "ER",
                      "BB", "SO", "SHO", "BF", "P-OAB", "2B-A", "3B-A", "Bk", "HR-A",
                      "WP", "HB", "IBB", "Inh Run", "Inh Run Score", "SHA", "SFA",
                      "Pitches", "GO", "FO", "W", "L", "SV", "KL", "team_id", "conference_id")
    
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(character_cols), function(x){as.character(x)})
    )
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(numeric_cols), function(x){as.numeric(as.character(x))})
    )
    
  } else {
    
    type_id <- baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_season_ids.rds") |>
      dplyr::filter(.data$season == year) |>
      dplyr::mutate(fielding_id = pitching_id + 1) |>
      dplyr::select("fielding_id")
    url <- paste0("http://stats.ncaa.org/teams/",team_id,"/season_to_date_stats?year_stat_category_id=",type_id)
    
    payload <- url |>
      xml2::read_html()
    
    data_read <- payload
    
    data <- (data_read |>
               rvest::html_elements("table"))[[1]] |>
      rvest::html_table()
    
    df <- tibble::tibble(data)
    df$year <- year
    df$team_id <- team_id
    
    if (!"B/T" %in% names(df)) {
      df$`B/T` <- NA
    }
    
    if (!"Ht" %in% names(df)) {
      df$Ht <- NA
    }
    
    suppressWarnings({
      df <- dplyr::mutate(df,`#` = as.numeric(`#`))
      df <- dplyr::filter(df,!is.na(`#`))
    }
    )
    
    df <- df |>
      dplyr::left_join(baseballr:::rds_from_url("https://raw.githubusercontent.com/robert-frey/college-baseball/main/ncaa_team_lookup.rds"), by = c("team_id" = "team_id", "year" = "year"))
    df <- df |>
      dplyr::select("year", "team_name", "conference", "division", tidyr::everything())
    
    df <- df |> dplyr::select(
      "year","team_name","conference","division","Jersey"="#","Player",
      "Yr","Pos","GP","GS","PO","A","E","FldPct",
      "CI","PB","SBA","CSB","IDP","TP",
      "Ht","B/T","team_id","conference_id")
    
    character_cols <- c("year", "team_name", "conference", "Jersey", "Player",
                        "Yr", "Pos","Ht","B/T")
    
    numeric_cols <- c("division",  "GP", "GS", "PO", "A", "E",
                      "FldPct", "CI", "PB", "SBA", "CSB", "IDP", "TP",
                      "team_id","conference_id")
    
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(character_cols), function(x){as.character(x)})
    )
    suppressWarnings(
      df <- df |>
        dplyr::mutate_at(dplyr::vars(numeric_cols), function(x){as.numeric(as.character(x))})
    )
  }
  
  player_url <- data_read |>
    rvest::html_elements('#stat_grid a') |>
    rvest::html_attr('href') |>
    as.data.frame() |>
    dplyr::rename("player_url" = 1) |>
    dplyr::mutate(player_url = paste0('http://stats.ncaa.org', .data$player_url))
  
  player_names_join <- data_read |>
    rvest::html_elements('#stat_grid a') |>
    rvest::html_text() |>
    as.data.frame() |>
    dplyr::rename("player_names_join" = 1)
  
  player_id <-
    gsub("http://stats.ncaa.org/players/","",gsub("\\?.*","",player_url$player_url)) |>
    as.data.frame() |>
    dplyr::rename("player_id" = 1)
  
  player_url_comb <- dplyr::bind_cols(player_names_join, player_id, player_url)
  
  df <- df |>
    dplyr::left_join(player_url_comb, by = c('Player' = 'player_names_join'))
  df <- df |>
    dplyr::rename("player_name" = "Player")
  
  df <- df |>
    dplyr::mutate_at(dplyr::vars(player_url), as.character) |>
    dplyr::mutate_at(c("conference_id", "player_id", "year"), as.integer) |>
    dplyr::mutate_if(is.numeric, ~tidyr::replace_na(.,0))
  
  return(df)
  
  
}

#### SIDEARM HITTING ####
side <- rost %>% dplyr::filter( 
  Site == "Sidearm")

s_hitting_stats <- function(base_url, team_name) {

if (team_name == "UC-Colorado Springs") {
rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=283"),flatten=T)[['roster']])
} else if (team_name == "Shippensburg") {
rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=556"),flatten=T)[['roster']])
} else if (team_name == "Sioux Falls") {
rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=573"),flatten=T)[['roster']])
  
} else if (team_name == "Frostburg State") {
  rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml_2.aspx?format=json&roster_id=587"),flatten=T)[['roster']])
  
}  else {
rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&path=baseball"),flatten=T)[['roster']])
}
  
rost <- rost %>% dplyr::mutate(stats_url = paste0(base_url,"/services/roster_bio_stats.ashx?rp_id=",rp_id,"&sport=baseball&year=2026"))

fetch_stats <- function(stats_url) {
  
  bb <- tryCatch(jsonlite::fromJSON(stats_url), error = function(e) return(NULL))
  
  if (is.null(bb) || is.null(bb[["stats"]][["game_by_game_stats"]][["hitting"]])) {
    return(NULL)  # Skip if no data
  }
  
  cc <- bb[["stats"]][["game_by_game_stats"]][["hitting"]]
  
  if (!is.data.frame(cc)) {
    return(NULL)
  }
  
  cc <- cc %>%
    dplyr::mutate(
      Player = paste(bb[["bio"]][["first_name"]], bb[["bio"]][["last_name"]]),
      jersey = bb[["bio"]][["jersey_number"]],
      position = bb[["bio"]][["position"]],
      class = bb[["bio"]][["academic_class"]],
      date = bb[["stats"]][["game_by_game_stats"]][["date"]],
      #date = as.Date(date),
      opponent = bb[["stats"]][["game_by_game_stats"]][["opponent"]],
      opponent = ifelse(opponent != "Total",stringr::str_extract(opponent, "(?<=\\>)[^<]+(?=</a>)"),opponent),
      opponent = stringr::str_squish(opponent)
    ) %>%
    dplyr::mutate_at(dplyr::vars(at_bats:fly_outs), as.numeric) %>%
    mutate(
      TB = ((hits - doubles - triples - home_runs) + (2 * doubles) + (3 * triples) + (4 * home_runs)),
      BA = round(hits / at_bats, 3),
      BA = ifelse(is.nan(BA),0,BA),
      OBP = round((hits + walks + hit_by_pitch) / (at_bats + walks + hit_by_pitch + sacrifice_flies), 3),
      OBP = ifelse(is.nan(OBP),0,OBP),
      SLG = round(TB / at_bats, 3),
      SLG = ifelse(is.nan(SLG),0,SLG),
      PA = at_bats + walks + hit_by_pitch + sacrifice_hits + sacrifice_flies,
      G = nrow(.) - 1,
      school = team_name
    ) %>%
    dplyr::mutate(dplyr::across(where(is.numeric), ~ tidyr::replace_na(.x, 0))) %>%
    dplyr::select(date,
      Player, school,opponent,jersey, position, class, G, PA, AB = at_bats, BA, OBP, SLG,
      R = runs_scored, H = hits, `2B` = doubles, `3B` = triples, HR = home_runs,
      RBI = runs_batted_in, TB, BB = walks, SO = strikeouts, HBP = hit_by_pitch,
      SB = stolen_bases, CS = caught_stealing, SF = sacrifice_flies, SH = sacrifice_hits
    )
  
  return(cc)
}

results <- rost$stats_url %>% purrr::map_df(fetch_stats)

return(results)
}
library(furrr)
plan("multisession", workers = 2)
safe_hit <- purrr::safely(s_hitting_stats)
tic()
j <- 1:nrow(side) %>% furrr::future_map(function(x) safe_hit(side$URL[x],side$School[x]), .progress = T)
toc()

j2 <- j %>% map('result') %>% bind_rows()

##### PRESTO HITTING ####
pres <- rost %>% dplyr::filter(Site == "Presto")
tms <- collegebaseball::ncaa_teams(2026,2) %>%
  dplyr::select(`NCAA name`=team_name,team_id)
pres <- dplyr::left_join(pres,tms,by=c("NCAA name"))

pres_stats <- function(tid, side, tm) {
  
  cc <- ncaa_statistics(team_id = tid, year = 2026, type = side)
  
  Sys.sleep(sample(runif(25,min = .0009123224351, max = .1),1))
  
  if (side == "batting") {
  cc <- cc %>%
    dplyr::mutate(date = NA,opponent = "Total",
                  PA = AB+BB+HBP+SF+SH,
                  team_name = tm) %>%
    dplyr::select(date,
                  Player=player_name, school=team_name,opponent,jersey=Jersey, position=Pos, 
                  class=Yr, G=GP,PA,AB,BA, OBP=OBPct, SLG=SlgPct,
                  R, H, `2B`, `3B`, HR,RBI, TB, BB, SO=K, HBP,
                  SB, CS, SF, SH
    )
  } else {
    cc <- cc %>%      
      dplyr::mutate(date = NA,opponent = "Total",
                              team_name = tm,
                    `APP-GS`=paste0(App,"-",GS),
                    `W-L`=paste0(W,"-",L),
                    CG = 0,
                    `BB%`=100*round(BB/BF,3),
                    `K%`=100*round(SO/BF,3),
                    BAA = round(H/`P-OAB`,3),
                    floor_ip = floor(IP)*3,
                    addl_outs = (IP %% 1)*10,
                    outs = floor_ip + addl_outs,
                    WHIP = round((H+BB)/(outs/3),2)) %>%
      dplyr::select(date,
                    Player=player_name, school=team_name,opponent,jersey=Jersey, class=Yr,
                    `APP-GS`,`W-L`,ERA,IP,BF,
                    CG, SHO,H,R,ER,BB,SO,
                    `BB%`,`K%`,WHIP,BAA,`2B`=`2B-A`,`3B`=`3B-A`,HR=`HR-A`,
                    HB,FO,GO,WP,BK=Bk)
    
    
  }
  
  return(cc)
}

safe_pres <- purrr::safely(pres_stats)

j3 <- 1:nrow(pres) %>% purrr::map(function(x) safe_pres(pres$team_id[x],"batting",pres$School[x]), .progress = T)

 j4 <- j3 %>% purrr::map('result') %>% dplyr::bind_rows()

#### SIDEARM PITCHING ####
s_pitching_stats <- function(base_url, team_name) {
  
  if (team_name == "UC-Colorado Springs") {
    rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=283"),flatten=T)[['roster']])
  } else if (team_name == "Shippensburg") {
    rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=556"),flatten=T)[['roster']])
  } else if (team_name == "Sioux Falls") {
    rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&roster=573"),flatten=T)[['roster']])
    
  } else if (team_name == "Frostburg State") {
    rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml_2.aspx?format=json&roster_id=587"),flatten=T)[['roster']])
    
  }  else {
    rost <- tibble::tibble(jsonlite::fromJSON(paste0(base_url,"/services/roster_xml.aspx?format=json&path=baseball"),flatten=T)[['roster']])
  }
  
  rost <- rost %>% dplyr::mutate(stats_url = paste0(base_url,"/services/roster_bio_stats.ashx?rp_id=",rp_id,"&sport=baseball&year=2026"))
  
  fetch_stats <- function(stats_url) {
    
    bb <- tryCatch(jsonlite::fromJSON(stats_url), error = function(e) return(NULL))
    
    if (is.null(bb) || is.null(bb[["stats"]][["game_by_game_stats"]][["pitching"]])) {
      return(NULL)  # Skip if no data
    }
    
    cc <- bb[["stats"]][["game_by_game_stats"]][["pitching"]]
    
    if (!is.data.frame(cc)) {
      return(NULL)
    }
    
    cc <- cc %>%
      mutate(
        Player = paste(bb[["bio"]][["first_name"]], bb[["bio"]][["last_name"]]),
        jersey = bb[["bio"]][["jersey_number"]],
        position = bb[["bio"]][["position"]],
        class = bb[["bio"]][["academic_class"]],
        date = bb[["stats"]][["game_by_game_stats"]][["date"]],
        #date = as.Date(date),
        opponent = bb[["stats"]][["game_by_game_stats"]][["opponent"]],
        opponent = ifelse(opponent != "Total",stringr::str_extract(opponent, "(?<=\\>)[^<]+(?=</a>)"),opponent),
        opponent = stringr::str_squish(opponent),
        wins = ifelse(wins == "1-0",1,wins),
        losses = ifelse(losses == "0-1",1,losses)
       ) %>%
       mutate_at(vars(wins:pickoff), as.numeric) %>%
      dplyr::filter(batters_faced > 0) %>%
      dplyr::mutate(
        wins = ifelse(opponent == "Total",sum(wins),wins),
        losses = ifelse(opponent == "Total",sum(losses),losses),
        APP = ifelse(opponent == "Total", nrow(.)-1,1),
        floor_ip = floor(innings_pitched)*3,
        addl_outs = (innings_pitched %% 1)*10,
        outs = floor_ip + addl_outs,
        ERA = round((earned_runs_allowed*9)/(outs/3),2),
        WHIP = round((hits_allowed+walks_allowed)/(outs/3),2),
        BAA = round(hits_allowed/opponent_at_bats,3),
        `APP-GS` = paste0(APP,"-",games_started),
        `W-L` = paste0(wins,"-",losses),
        school = team_name,
      `BB%` = 100*round(walks_allowed/batters_faced,3),
      `K%` = 100*round(strikeouts/batters_faced,3)
      ) %>%
      dplyr::mutate(dplyr::across(where(is.numeric), ~ tidyr::replace_na(.x, 0))) %>%
      dplyr::select(date,
                     Player, school,opponent,jersey, class,
                    `APP-GS`,`W-L`,ERA,IP=innings_pitched,BF=batters_faced,
                    CG = games_completed, SHO = shutouts,
                    H=hits_allowed,R=runs_allowed,
                    ER=earned_runs_allowed,BB=walks_allowed,SO=strikeouts,
                    `BB%`,`K%`,
                    WHIP,BAA,`2B`=doubles_allowed,`3B`=triples_allowed,HR=homeruns_allowed,
                    HB = hit_batters,FO=flyouts,GO=groundouts,
                    WP=wild_pitches,BK = balks)
    
    return(cc)
  }
  
  results <- rost$stats_url %>% purrr::map_df(fetch_stats)
  
  return(results)
}
#test <- s_pitching_stats(side$URL[135],side$School[135])

plan("multisession", workers = 2)
safe_pitch <- purrr::safely(s_pitching_stats)
tic()
p <- 1:nrow(side) %>% furrr::future_map(function(x) safe_pitch(side$URL[x],side$School[x]), .progress = T)
toc()
p2 <- p %>% map('result') %>% bind_rows()


#### PRESTO PITCHING ####
p3 <- 1:nrow(pres) %>% purrr::map(function(x) safe_pres(pres$team_id[x],"pitching",pres$School[x]), .progress = T)

p4 <- p3 %>% purrr::map('result') %>% dplyr::bind_rows()

b_all <- dplyr::bind_rows(j2,j4) %>%
  dplyr::mutate(class = dplyr::case_when(class == "Senior" ~ "Sr",
                                         class == "Redshirt Senior" ~ "R-Sr",
                                         class == "Redshirt Junior" ~ "R-Jr",
                                         class == "Junior" ~ "Jr",
                                         class == "Sophomore" ~ "So",
                                         class == "Redshirt Sophomore" ~ "R-So",
                                         class == "Redshirt Freshman" ~ "R-Fr",
                                         class == "Freshman" ~ "Fr",
                                         class == "Fifth Year" ~ "Gr",
                                         class == "Sixth Year" ~ "Gr",
                                         class == "Graduate Student" ~ "Gr",
                                         TRUE ~ class))
p_all <- dplyr::bind_rows(p2,p4) %>%
  dplyr::mutate(class = dplyr::case_when(class == "Senior" ~ "Sr",
                                         class == "Redshirt Senior" ~ "R-Sr",
                                         class == "Redshirt Junior" ~ "R-Jr",
                                         class == "Junior" ~ "Jr",
                                         class == "Sophomore" ~ "So",
                                         class == "Redshirt Sophomore" ~ "R-So",
                                         class == "Redshirt Freshman" ~ "R-Fr",
                                         class == "Freshman" ~ "Fr",
                                         class == "Fifth Year" ~ "Gr",
                                         class == "Sixth Year" ~ "Gr",
                                         class == "Graduate Student" ~ "Gr",
                                         TRUE ~ class))

p_all <- p_all %>% mutate(W = as.numeric(gsub('-.*','',`W-L`)), L = as.numeric(gsub('.*-','',`W-L`)),
                          W = ifelse(is.na(W),1,W), L = ifelse(is.na(L),1,L))

wl <- p_all %>% filter(opponent != "Total") %>% group_by(Player,school) %>% summarise(W = sum(W), L = sum(L)) %>%
  ungroup() %>% mutate(val = paste0(W,"-",L), opponent = "Total") %>% dplyr::select(Player,school,opponent,val)

p_all <- left_join(p_all,wl,by=c("Player","school","opponent")) %>% mutate(`W-L` = ifelse(opponent == "Total",val,`W-L`)) %>% select(-val)

standings <- jsonlite::fromJSON("https://pearatings.com/api/d2-cbase/conference-view")[['conferences']] %>%
  tidyr::unnest(teams) %>% tidyr::unnest(c(record,conf_record), names_repair = "unique") %>%
  mutate(overall = paste0(`wins...10`,"-",`losses...11`),
         overall = case_when(team %in% c("Lenoir-Rhyne","Mars Hill","Regis (CO)","UCCS") ~ paste0(`wins...10`,"-",`losses...11`-1,"-",1),
                             TRUE ~ overall),
         overall_pct = round(`wins...10`/(`wins...10`+`losses...11`),3),
         conference_record = paste0(`wins...12`,"-",`losses...13`),
         conference_record = case_when(team %in% c("Lenoir-Rhyne","Mars Hill","Regis (CO)","UCCS") ~ paste0(`wins...12`,"-",`losses...13`-1,"-",1),
                             TRUE ~ conference_record),
         conference_pct = round(`wins...12`/(`wins...12`+`losses...13`),3)) %>%
  dplyr::select(`NCAA name`=team,conference, overall, overall_pct, conference_record,conference_pct) %>%
    dplyr::left_join(.,rost %>% dplyr::select(1,school=2),by="NCAA name") %>% dplyr::select(school,conference:conference_pct) %>%
    dplyr::filter(!is.na(school))

write_parquet(b_all, "d2_hitting.parquet")
write_parquet(p_all, "d2_pitching.parquet")
write_parquet(standings,"d2_standings.parquet")

drive_put("d2_hitting.parquet", path = as_id("1IOhiCgd2q2C-idE0AoxOITX-NuMpwcno"))
drive_put("d2_pitching.parquet", path = as_id("1IOhiCgd2q2C-idE0AoxOITX-NuMpwcno"))
drive_put("d2_standings.parquet", path = as_id("1IOhiCgd2q2C-idE0AoxOITX-NuMpwcno"))
