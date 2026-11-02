# Loading Libraries ----

library(dplyr)
library(sqldf)
library(plotly)
library(eurocontrol)
library(tidyverse)
library(openxlsx)
library(xlsx)
library(glue)
library(readxl)

# Should the data be updated? ----
# Read schedule
schedule <- read_excel(
  "C:/Users/ncashman/EUROCONTROL/ECTL - Performance Review Unit - 08 FACT SHEETS AND DASHBOARD/Update dates/Dates to update dashboard.xlsx",
  sheet = "Sheet1"
)

# Make sure Excel dates are treated as dates
schedule <- schedule %>%
  mutate(date = as.Date(`Dates to update xlsx files`))

today <- Sys.Date()

# Check whether script should run today
run_today <- any(
  schedule$date == today,
  na.rm = TRUE
)

if (!run_today) {
  message("Today (", today, ") is not scheduled. Exiting.")
  quit(save = "no", status = 0)
}

message("Today (", today, ") is scheduled. Starting script...")

##loading data ----
location <- "//ihx-vdm05/LIVE_var_www_performance$/data/download/airport_dashboard/"

options(dplyr.summarise.inform = FALSE)

conn_read = eurocontrol::db_connection(schema = "PRU_READ")


start_time <- '01-01-2022'
end_time <- '01-01-2027'

#Airport list
airport_list <-  as_tibble(tbl( conn_read, sql("SELECT DISTINCT AIRPORT FROM PRU_AIRPORT.V_APT_DB_AIRPORT") ))

#testing filter
#airport_list <- airport_list %>% filter(AIRPORT=='EHAM')

##TRAFFIC ----
### TRAFFIC_MARKET_SEGMEMT ----
traffic_ms_data <- function(start_time, end_time) {
  #SQL
  traffic_sql <- glue("
SELECT  traffic_m.*, TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY') as FLT_DATE
FROM PRU_AIRPORT.V_APT_DB_TRAFFIC_MARKET  traffic_m
                      WHERE TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  traffic <- tbl( conn_read, sql(traffic_sql) ) %>%
    collect() %>%
    group_by(AIRPORT, YEAR, MONTH_NUM, RULE_NAME) %>%
    summarise(NB_FLIGHT=sum(NB_FLIGHT)) %>%
    rename( MONTH = MONTH_NUM,
            MARKET_SEGMENT = RULE_NAME) %>%
    arrange(YEAR, MONTH, MARKET_SEGMENT)
}

traffic_ms <- traffic_ms_data(start_time,end_time)

### TRAFFIC ----
traffic_data <- function(start_time, end_time) {
  #SQL
  traffic_sql <- glue("SELECT * FROM PRU_AIRPORT.V_APT_DB_TRAFFIC
                      WHERE FLT_DATE<LAST_DAY(ADD_MONTHS(sysdate, -1)) AND
                      FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')")


  #connecting to data in oracle
  traffic <- tbl( conn_read, sql(traffic_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE),
           FLT_TOT = TTF,
           FLT_TOT_PREV_YEAR = TTF_PREV_YEAR,
           FLT_AVG_ROLLING_WEEK = TTF_AVG_ROLLING_WEEK) %>%
    arrange(FLT_DATE) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY,
           FLT_TOT, FLT_AVG_ROLLING_WEEK, FLT_DATE_PREV_YEAR ,FLT_TOT_PREV_YEAR)
}

traffic <- traffic_data(start_time,end_time)



### THROUGHPUT ----
throughput_data <- function(start_time, end_time) {
  #SQL
  throughput_sql <- glue("SELECT AIRPORT,
                                 extract (year from FLT_DATE) as YEAR,
                                 extract(month from FLT_DATE) as MONTH,
                                 TIME,
                                 PHASE,
                                 AVG(PCT99_RHM) as PEAK_SERVICE_RATE,
                                 AVG(ROLLING_HOUR_MVT) as AVG_THROUGHPUT_RATE
                                 FROM PRU_AIRPORT.V_APT_DB_TRAFFIC_THROUGHPUT
                                 WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')
                                 GROUP BY extract(month from FLT_DATE),
                                 extract (year from FLT_DATE),
                                 AIRPORT,
                                 TIME,
                                 PHASE")


  #connecting to data in oracle
  throughput <- tbl( conn_read, sql(throughput_sql) ) %>%
    collect() %>%
    arrange(YEAR, MONTH, TIME, PHASE)
}

throughput <- throughput_data(start_time,end_time)


###ATFM Delay ----
atfm_dly_data <- function(start_time, end_time) {
  #SQL
  atfm_dly_sql <- glue("SELECT *
FROM PRUDEV.V_PRU_FAC_TDC_ARP_ARR_DD
                      WHERE FLIGHT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLIGHT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')")

  #connecting to data in oracle
  atfm_dly <- as_tibble(tbl( conn_read, sql(atfm_dly_sql) )) %>%
    mutate_if(is.numeric, ~replace(., is.na(.), 0)) %>%
    mutate(FLT_DATE = as.Date(FLIGHT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE),
           AIRPORT=ARP_CODE,
           TOT_FLT = TTF_ARR,
           `Total Delay`=TDM_ARP_ARR,
           `Capacity ATC`=TDM_ARP_ARR_C,
           `Staffing ATC`=TDM_ARP_ARR_S,
           `Disruption ATC`=TDM_ARP_ARR_I+TDM_ARP_ARR_T,
           Weather=TDM_ARP_ARR_D+TDM_ARP_ARR_W ,
           Capacity=TDM_ARP_ARR_G+TDM_ARP_ARR_M +TDM_ARP_ARR_R+TDM_ARP_ARR_V  ,
           Disruption=TDM_ARP_ARR_A+TDM_ARP_ARR_E+TDM_ARP_ARR_NA+TDM_ARP_ARR_O,
           Events=TDM_ARP_ARR_P) %>%
    arrange(FLT_DATE) %>%
    select(AIRPORT,FLT_DATE,YEAR,MONTH,DAY,TOT_FLT,`Total Delay`,`Capacity ATC`,
           `Staffing ATC`,`Disruption ATC`,Weather,Capacity,Disruption,Events)

}

atfm_dly <- atfm_dly_data(start_time,end_time)

###ATFM Slot ----
atfm_slot_data <- function(start_time, end_time) {
  #SQL
  atfm_slot_sql <- glue("SELECT  *
  FROM PRU_AIRPORT.V_APT_DB_ATFM_SLOT
                      WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')")

  #connecting to data in oracle
  atfm_slot <- as_tibble(tbl( conn_read, sql(atfm_slot_sql) )) %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(TOT_FLT = FLT_DEP_1,
           TOT_REGULATED_FLT = FLT_DEP_REG_1,
           TOT_WITHIN_STW_FLT= FLT_DEP_IN_1,
           TOT_BEFORE_STW_FLT= FLT_DEP_OUT_EARLY_1,
           TOT_AFTER_STW_FLT= FLT_DEP_OUT_LATE_1
           ) %>%
    arrange(FLT_DATE) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, TOT_FLT, TOT_REGULATED_FLT, TOT_WITHIN_STW_FLT, TOT_BEFORE_STW_FLT,TOT_AFTER_STW_FLT)
}

atfm_slot <- atfm_slot_data(start_time,end_time)

###CDO/CCO ----
cdo_cco_year_data <- function(start_time, end_time) {
  #SQL
  cdo_cco_year_sql <- glue("
SELECT  cdo_cco.*,TO_DATE('01' || '-' || '12' || '-' || YEAR,'DD-MM-YYYY') as FLT_DATE
FROM PRUTEST.CDO_CCO_YEAR_AIRPORT cdo_cco
                      WHERE TO_DATE('01' || '-' || '01' || '-' || YEAR,'DD-MM-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01' || '-' || '12'  || '-' || YEAR,'DD-MM-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  cdo_cco_year <- tbl( conn_read, sql(cdo_cco_year_sql) ) %>%
    collect() %>%
    rename(AIRPORT = APT_ICAO,
           TOT_CLIMB_FLT = NBR_FLIGHTS_CLIMB,
           TOT_DESCENT_FLT = NBR_FLIGHTS_DESCENT,
           TOT_CCO_FLT = NBR_CCO_FLIGHTS,
           TOT_CCO_BELOW_10000_FLT = NBR_CCO_FLIGHTS_BELOW_10000,
           TOT_CDO_FLT = NBR_CDO_FLIGHTS,
           TOT_CDO_BELOW_7000_FLT = NBR_CDO_FLIGHTS_BELOW_7000) %>%
    arrange(YEAR) %>%
    select(AIRPORT,
           YEAR,  TOT_TIME_LEVEL_SECONDS_CLIMB,
           TOT_TIME_LEVEL_SECONDS_CLIMB_BELOW_10000,
           TOT_TIME_LEVEL_SECONDS_DESCENT,
           TOT_TIME_LEVEL_SECONDS_DESCENT_BELOW_7000,
           TOT_CLIMB_FLT,
           TOT_DESCENT_FLT,
           TOT_CCO_FLT,
           TOT_CCO_BELOW_10000_FLT,
           TOT_CDO_FLT,
           TOT_CDO_BELOW_7000_FLT,
           MEDIAN_CCO_ALT, MEDIAN_CDO_ALT,
           TOT_DELTA_CO2_KG_CLIMB,
           TOT_DELTA_CO2_KG_CLIMB_BELOW_10000,
           TOT_DELTA_CO2_KG_DESCENT,
           TOT_DELTA_CO2_KG_DESCENT_BELOW_7000
    )
}

cdo_cco_year <- cdo_cco_year_data(start_time,end_time)

###month ----
cdo_cco_month_data <- function(start_time, end_time) {
  #SQL
  cdo_cco_month_sql <- glue("
SELECT  cdo_cco.*
FROM PRUTEST.CDO_CCO_MONTH_AIRPORT cdo_cco
                       WHERE TO_DATE('01' || '-' || MONTH_MON || '-' || YEAR,'DD-MON-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01' || '-' || MONTH_MON  || '-' || YEAR,'DD-MON-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  cdo_cco_month <- tbl( conn_read, sql(cdo_cco_month_sql) ) %>%
    collect() %>%
    rename(AIRPORT = APT_ICAO,
           YEAR = YEAR,
           MONTH = MONTH_NUM,
           TOT_DELTA_CO2_KG_CLIMB_BELOW_10000 = TOT_DELTA_CO2_KG_CLIMB_BLW_100,
           TOT_DELTA_CO2_KG_DESCENT_BELOW_7000 = TOT_DELTA_CO2_KG_DESC_BLW_70,
           TOT_TIME_LEVEL_SECONDS_CLIMB_BELOW_10000 = TOT_TIME_LVL_SEC_CLIMB_BLW_100,
           TOT_TIME_LEVEL_SECONDS_DESCENT_BELOW_7000 = TOT_TIME_LEVEL_SEC_DESC_BLW_70,
           TOT_CLIMB_FLT = NBR_FLIGHTS_CLIMB,
           TOT_DESCENT_FLT = NBR_FLIGHTS_DESCENT,
           TOT_CCO_FLT = NBR_CCO_FLIGHTS,
           TOT_CCO_BELOW_10000_FLT = NBR_CCO_FLIGHTS_BELOW_10000,
           TOT_CDO_FLT = NBR_CDO_FLIGHTS,
           TOT_CDO_BELOW_7000_FLT = NBR_CDO_FLIGHTS_BELOW_7000) %>%
    arrange(YEAR, MONTH) %>%
    select(AIRPORT,
            YEAR, MONTH,
           TOT_TIME_LEVEL_SECONDS_CLIMB,
           TOT_TIME_LEVEL_SECONDS_CLIMB_BELOW_10000,
           TOT_TIME_LEVEL_SECONDS_DESCENT,
           TOT_TIME_LEVEL_SECONDS_DESCENT_BELOW_7000,
           TOT_CLIMB_FLT,
           TOT_DESCENT_FLT,
           TOT_CCO_FLT,
           TOT_CCO_BELOW_10000_FLT,
           TOT_CDO_FLT,
           TOT_CDO_BELOW_7000_FLT,
           MEDIAN_CCO_ALT, MEDIAN_CDO_ALT,
           TOT_DELTA_CO2_KG_CLIMB,
           TOT_DELTA_CO2_KG_CLIMB_BELOW_10000,
           TOT_DELTA_CO2_KG_DESCENT,
           TOT_DELTA_CO2_KG_DESCENT_BELOW_7000
    )
}

cdo_cco_month <- cdo_cco_month_data(start_time,end_time)

###day ----
cdo_cco_day_data <- function(start_time, end_time) {
  #SQL
  cdo_cco_day_sql <- glue("
SELECT  cdo_cco.*,TO_DATE(DAY || '-' || MONTH_MON || '-' || YEAR,'DD-MON-YYYY') as FLT_DATE
FROM PRUTEST.CDO_CCO_DAY_AIRPORT cdo_cco
                      WHERE TO_DATE(DAY || '-' || MONTH_MON || '-' || YEAR,'DD-MON-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE(DAY || '-' || MONTH_MON  || '-' || YEAR,'DD-MON-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  cdo_cco_day <- tbl( conn_read, sql(cdo_cco_day_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(AIRPORT = APT_ICAO,
           TOT_CLIMB_FLT = NBR_FLIGHTS_CLIMB,
           TOT_DESCENT_FLT = NBR_FLIGHTS_DESCENT,
           TOT_CCO_FLT = NBR_CCO_FLIGHTS,
           TOT_CCO_BELOW_10000_FLT = NBR_CCO_FLIGHTS_BELOW_10000,
           TOT_CDO_FLT = NBR_CDO_FLIGHTS,
           TOT_CDO_BELOW_7000_FLT = NBR_CDO_FLIGHTS_BELOW_7000) %>%
    arrange(FLT_DATE) %>%
    select(AIRPORT, FLT_DATE,
           YEAR, MONTH, DAY, TOT_TIME_LEVEL_SECONDS_CLIMB,
           TOT_TIME_LEVEL_SECONDS_CLIMB_BELOW_10000,
           TOT_TIME_LEVEL_SECONDS_DESCENT,
           TOT_TIME_LEVEL_SECONDS_DESCENT_BELOW_7000,
           TOT_CLIMB_FLT,
           TOT_DESCENT_FLT,
           TOT_CCO_FLT,
           TOT_CCO_BELOW_10000_FLT,
           TOT_CDO_FLT,
           TOT_CDO_BELOW_7000_FLT,
           MEDIAN_CCO_ALT, MEDIAN_CDO_ALT,
           TOT_DELTA_CO2_KG_CLIMB,
           TOT_DELTA_CO2_KG_CLIMB_BELOW_10000,
           TOT_DELTA_CO2_KG_DESCENT,
           TOT_DELTA_CO2_KG_DESCENT_BELOW_7000
           )
}

cdo_cco_day <- cdo_cco_day_data(start_time,end_time)



###ASMA ----
asma_data <- function(start_time, end_time) {
  #SQL
  asma_sql <- glue("
SELECT  * FROM PRU_AIRPORT.V_STAT_ASMA_PIP_RELEASE_DAY
                      WHERE MVT_DD>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      MVT_DD<TO_DATE ('{end_time}', 'dd-mm-yyyy')")

  #connecting to data in oracle
  asma <- as_tibble(tbl( conn_read, sql(asma_sql) )) %>%
    mutate(FLT_DATE = as.Date(MVT_DD),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(AIRPORT = ADEP_ICAO,
           RUNWAY = AP_C_RWY,
           TOT_FLT = N) %>%
    arrange(FLT_DATE, RUNWAY) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, RUNWAY,
           TOT_FLT, REF_ASMA_TIME, ADD_ASMA_TIME)
}

asma <- asma_data(start_time,end_time)

asma_all <- asma %>%
  group_by(AIRPORT, FLT_DATE, YEAR, MONTH, DAY) %>%
  summarise(TOT_FLT = sum(TOT_FLT),
            REF_ASMA_TIME = sum(REF_ASMA_TIME),
            ADD_ASMA_TIME = sum(ADD_ASMA_TIME)) %>%
  arrange(FLT_DATE)

###TXIN ----
txin_data <- function(start_time, end_time) {
  #SQL
  txin_sql <- glue("
SELECT  txin.*, TO_DATE(MVT_DD,'YYYY-MM-DD') as MVT_DD_date
FROM PRU_AIRPORT.V_STAT_TXIN_PIP_RELEASE_DAY txin
                      WHERE TO_DATE(MVT_DD,'YYYY-MM-DD')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE(MVT_DD,'YYYY-MM-DD')<TO_DATE ('{end_time}', 'dd-mm-yyyy')")

  #connecting to data in oracle
  txin <- tbl( conn_read, sql(txin_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(MVT_DD_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(AIRPORT = ADEP_ICAO,
           RUNWAY = AP_C_RWY,
           TOT_FLT = N) %>%
    arrange(FLT_DATE, RUNWAY) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, RUNWAY, TOT_FLT, REF_TAXI_IN_TIME,ADD_TAXI_IN_TIME)
}

txin <- txin_data(start_time,end_time)

txin_all <- txin %>%
  group_by(AIRPORT, FLT_DATE, YEAR, MONTH, DAY) %>%
  summarise(TOT_FLT = sum(TOT_FLT),
            REF_TAXI_IN_TIME = sum(REF_TAXI_IN_TIME),
            ADD_TAXI_IN_TIME = sum(ADD_TAXI_IN_TIME)) %>%
  arrange(FLT_DATE)

###TXOT ----
txot_data <- function(start_time, end_time) {
  #SQL
  txot_sql <- glue("
SELECT  txot.*, TO_DATE(MVT_DD,'YYYY-MM-DD') as MVT_DD_DATE
FROM PRU_AIRPORT.V_STAT_TXOT_PIP_RELEASE_DAY  txot
                      WHERE TO_DATE(MVT_DD,'YYYY-MM-DD')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE(MVT_DD,'YYYY-MM-DD')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
                   )

  #connecting to data in oracle
  txot <- tbl( conn_read, sql(txot_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(MVT_DD_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(AIRPORT = ADEP_ICAO,
           RUNWAY = AP_C_RWY,
           TOT_FLT = N) %>%
   arrange(FLT_DATE, RUNWAY) %>%
   select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, RUNWAY, TOT_FLT, REF_TAXI_OUT_TIME,ADD_TAXI_OUT_TIME)
}

txot <- txot_data(start_time,end_time)

txot_all <- txot %>%
  group_by(AIRPORT, FLT_DATE, YEAR, MONTH, DAY) %>%
  summarise(TOT_FLT = sum(TOT_FLT),
            REF_TAXI_OUT_TIME = sum(REF_TAXI_OUT_TIME),
            ADD_TAXI_IN_TIME = sum(ADD_TAXI_OUT_TIME)) %>%
  arrange(FLT_DATE)

###PREDEP DELAY ----
####ALL ----
predep_data <- function(start_time, end_time) {
  #SQL
  predep_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_PREDEP_DLY_ALL
                      WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
                   )

  #connecting to data in oracle
  predep <- tbl( conn_read, sql(predep_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
   arrange(FLT_DATE) %>%
   select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, NB_FL, AIRLINE, WEATHER, EN_ROUTE,SECURITY_AND_IMMIGRATION,
          DL_AIRPORT,REACTIONARY,MISCELLANEOUS,UNIDENTIFIED,OTHER)
}

predep <- predep_data(start_time,end_time)

####ATC ----
#####year ----
atc_year_data <- function(start_time, end_time) {
  #SQL
  atc_year_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_PREDEP_DLY_89_YY
                      WHERE TO_DATE('01-'|| '01' || '-' || YEAR,'DD-MM-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01-'|| '12' || '-' || YEAR,'DD-MM-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  atc_year <- tbl( conn_read, sql(atc_year_sql) ) %>%
    collect() %>%
  rename(AVG_ATC_DLY = DLY_89_PER_FL_RESTR,
         TOT_FLT = NB_FLIGHT) %>%
    select(AIRPORT, YEAR, AVG_ATC_DLY, TOT_FLT) %>%
    arrange(YEAR)
}

atc_year <- atc_year_data(start_time,end_time)

#####month ----
atc_month_data <- function(start_time, end_time) {
  #SQL
  atc_month_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_PREDEP_DLY_89_MM
                      WHERE TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  atc_year <- tbl( conn_read, sql(atc_month_sql) ) %>%
    collect() %>%
    rename(AVG_ATC_DLY = DLY_89_PER_FL_RESTR,
           TOT_FLT = NB_FLIGHT,
           MONTH = MONTH_NUM) %>%
    arrange(YEAR, MONTH) %>%
    select(AIRPORT, YEAR, MONTH, AVG_ATC_DLY, TOT_FLT)
}

atc_month <- atc_month_data(start_time,end_time)

#####day ----
atc_day_data <- function(start_time, end_time) {
  #SQL
  atc_day_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_PREDEP_DLY_89_DD
                      WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  atc_day <- tbl( conn_read, sql(atc_day_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(AVG_ATC_DLY = DLY_89_PER_FL_RESTR,
           TOT_FLT = NB_FLIGHT,
           MONTH = MONTH_NUM) %>%
    arrange(FLT_DATE) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, AVG_ATC_DLY, TOT_FLT)
}

atc_day <- atc_day_data(start_time,end_time)

###PUNCTUALITY ----
punctuality_data <- function(start_time, end_time) {
  #SQL
  punctuality_sql <- glue("
SELECT * FROM PRU_AIRPORT.V_APT_DB_PUNCTUALITY
                      WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  punctuality <- tbl( conn_read, sql(punctuality_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE),
           TOT_FLT = NB_FLT) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, PHASE, PUNCT_CAT,TOT_FLT)

  punctuality$PUNCT_CAT <- factor(
    punctuality$PUNCT_CAT,
    levels = c("[<=-31]", "[-16, -30]", "[- 5, -15]","[- 4, + 4]","[+ 5, +15]","[+16, +30]","[+31, +60]","[>=+61]")

  )
  punctuality <- punctuality %>% arrange(FLT_DATE, PHASE, PUNCT_CAT)
}

punctuality <- punctuality_data(start_time,end_time)

###Turnaround ----
####year and month ----
turn_month_data <- function(start_time, end_time) {
  #SQL
  turn_month_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_TURN_ARD_MM
                       WHERE TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      TO_DATE('01-'|| MONTH_MON || '-' || YEAR,'DD-MON-YYYY')<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  turn_year <- tbl( conn_read, sql(turn_month_sql) ) %>%
    collect() %>%
    rename(MONTH = MONTH_NUM,
           TOT_TURN_AROUND_FLT = NB_TURN_ARROUND,
           TOT_OVERSHOOT_FLT = NB_OVERSHOOT,
           TOT_ACTUAL_TT = TOT_ACTT_MIN,
           TOT_SCHED_TT = TOT_SDTT_MIN,
           TOT_DDI_G = TOT_ADTT_MIN,
           TOT_TDI = TOT_ERTT_MIN

    ) %>%
    arrange(YEAR,MONTH,AC_CLASS) %>%
    select(AIRPORT, YEAR, MONTH,  AC_CLASS,
           TOT_TURN_AROUND_FLT, TOT_OVERSHOOT_FLT,TOT_ACTUAL_TT,TOT_SCHED_TT,
           TOT_DDI_G, TOT_TDI)
}

turn_month <- turn_month_data(start_time,end_time)

####day ----
turn_day_data <- function(start_time, end_time) {
  #SQL
  turn_day_sql <- glue("
SELECT  *
FROM PRU_AIRPORT.V_APT_DB_TURN_ARD_DD
                      WHERE FLT_DATE>=TO_DATE ('{start_time}', 'dd-mm-yyyy') AND
                      FLT_DATE<TO_DATE ('{end_time}', 'dd-mm-yyyy')"
  )

  #connecting to data in oracle
  turn_day <- tbl( conn_read, sql(turn_day_sql) ) %>%
    collect() %>%
    mutate(FLT_DATE = as.Date(FLT_DATE),
           YEAR = year(FLT_DATE),
           MONTH = month(FLT_DATE),
           DAY = day(FLT_DATE)) %>%
    rename(TOT_TURN_AROUND_FLT = NB_TURN_ARROUND,
           TOT_OVERSHOOT_FLT = NB_OVERSHOOT,
           TOT_ACTUAL_TT = TOT_ACTT_MIN,
           TOT_SCHED_TT = TOT_SDTT_MIN,
           TOT_DDI_G = TOT_ADTT_MIN,
           TOT_TDI = TOT_ERTT_MIN,

           ) %>%
    arrange(FLT_DATE,AC_CLASS) %>%
    select(AIRPORT, FLT_DATE, YEAR, MONTH, DAY, AC_CLASS,
           TOT_TURN_AROUND_FLT,TOT_OVERSHOOT_FLT,TOT_ACTUAL_TT,TOT_SCHED_TT,
           TOT_DDI_G, TOT_TDI)
}

turn_day <- turn_day_data(start_time,end_time)


### Creating xlsx files ----
purrr::walk(airport_list$AIRPORT, function(airport) {
  ## Traffic ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "Traffic")
  openxlsx::addWorksheet(wb, "Traffic Market Segment")
  openxlsx::addWorksheet(wb, "Throughput")

  openxlsx::writeData(
    wb,
    "Traffic",
    filter(traffic, AIRPORT == airport)
  )


  openxlsx::writeData(
    wb,
    "Traffic Market Segment",
    filter(traffic_ms, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "Throughput",
    filter(throughput, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_Traffic.xlsx"),
    overwrite = TRUE
  )

  ## ATFM Delay ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "ATFM Delay")

  openxlsx::writeData(
    wb,
    "ATFM Delay",
    filter(atfm_dly, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_ATFM_Delay.xlsx"),
    overwrite = TRUE
  )

  ## ATFM Slot ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "ATFM Slot")

  openxlsx::writeData(
    wb,
    "ATFM Slot",
    filter(atfm_slot, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_ATFM_Slot.xlsx"),
    overwrite = TRUE
  )
  ## CDO/ CCO ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "Year")
  openxlsx::addWorksheet(wb, "Month")
  openxlsx::addWorksheet(wb, "Day")

  openxlsx::writeData(
    wb,
    "Year",
    filter(cdo_cco_year, AIRPORT == airport)
  )
  openxlsx::writeData(
    wb,
    "Month",
    filter(cdo_cco_month, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "Day",
    filter(cdo_cco_day, AIRPORT == airport)
  )
  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_CDO_CCO.xlsx"),
    overwrite = TRUE
  )

  ## ASMA ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "all Runways")
  openxlsx::addWorksheet(wb, "per Runway")


  openxlsx::writeData(
    wb,
    "all Runways",
    filter(asma_all, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "per Runway",
    filter(asma, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_ASMA.xlsx"),
    overwrite = TRUE
  )
  ## TXIN ----

  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "all Runways")
  openxlsx::addWorksheet(wb, "per Runway")

  openxlsx::writeData(
    wb,
    "all Runways",
    filter(txin_all, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "per Runway",
    filter(txin, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_TXIN.xlsx"),
    overwrite = TRUE
  )
  ## TXOT ----

  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "all Runways")
  openxlsx::addWorksheet(wb, "per Runway")

  openxlsx::writeData(
    wb,
    "all Runways",
    filter(txot_all, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "per Runway",
    filter(txot, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_TXOT.xlsx"),
    overwrite = TRUE
  )
  ## Predep Delay ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "Predep all")
  openxlsx::addWorksheet(wb, "Predep ATC Year")
  openxlsx::addWorksheet(wb, "Predep ATC Month")
  openxlsx::addWorksheet(wb, "Predep ATC Day")

  openxlsx::writeData(
    wb,
    "Predep all",
    filter(predep, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "Predep ATC Year",
    filter(atc_year, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "Predep ATC Month",
    filter(atc_month, AIRPORT == airport)
  )

  openxlsx::writeData(
    wb,
    "Predep ATC Day",
    filter(atc_day, AIRPORT == airport)
  )


  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_Predep_Delay.xlsx"),
    overwrite = TRUE
  )


  ## Punctuality ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "Punctuality")

  openxlsx::writeData(
    wb,
    "Punctuality",
    filter(punctuality, AIRPORT == airport)
  )

  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_Punctuality.xlsx"),
    overwrite = TRUE
  )
  ## Turnaround ----
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "Year and Month")
  openxlsx::addWorksheet(wb, "Day")

  openxlsx::writeData(
    wb,
    "Year and Month",
    filter(turn_month, AIRPORT == airport)
  )


  openxlsx::writeData(
    wb,
    "Day",
    filter(turn_day, AIRPORT == airport)
  )


  openxlsx::saveWorkbook(
    wb,
    file = paste0(location,airport, "_Turnaround.xlsx"),
    overwrite = TRUE
  )

})

print("Script Ended")
