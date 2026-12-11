# Documentation for the datasets in this package.
# Each block ends with the quoted name of the dataset it documents.

#' Chemical Concentrations
#'
#' Readings of a chemical process every two hours
#'
#' @format A data frame with 197 observations on the following 2 variables.
#'   \describe{
#'     \item{\code{t}}{Time index (1 to 197)}
#'     \item{\code{Chem}}{Chemical concentration}
#'   }
#'
#' @details Series A from the Box/Jenkins Time Series book.  Chemical concentration readings taken every two hours to get a time series of 197 values.
#'
#' @source page 525 - Box/Jenkins "Time Series: Forecasting and Control"
#'
#' @usage data("Chem197")
#' @keywords datasets
"Chem197"

#' Consumer Price Index
#'
#' Medical and Recreation components of the CPI (1991 to 2023)
#'
#' @format A data frame with 32 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1991 to 2023)}
#'     \item{\code{Medical}}{Medical component of the CPI}
#'     \item{\code{Recreation}}{Recreation component of the CPI}
#'   }
#'
#' @details Yearly medical and recreation components of the US Consumer Price Index from 1991 to 2023.
#'
#' @source Downloaded from the Bureau of Labor Statistics at https://www.bls.gov/CPI/#data
#'
#' @usage data("CPI")
#' @keywords datasets
"CPI"

#' Yearly Change in CPI (1914-2018)
#'
#' Consumer Price Index (CPI) change each year from 1914 to 2018
#'
#' @format A data frame with 105 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1914 to 2018)}
#'     \item{\code{Change}}{Change in the Consumer Price Index}
#'     \item{\code{t}}{Time index (1 to 105)}
#'   }
#'
#' @details Annual changes in the U.S. Consumer Price Index for the years 1914 through 2018.
#'
#' @source http://www.bls.gov/cpi/data.htm
#'
#' @usage data("CPIChange")
#' @keywords datasets
"CPIChange"

#' Monthly Crude Oil Prices (2019-2020)
#'
#' Average monthly price for crude oil (2019-2020)
#'
#' @format A data frame with 24 observations on the following 2 variables.
#'   \describe{
#'     \item{\code{Month}}{Month-Year}
#'     \item{\code{Price}}{Crude oil price (in $ per barrel)}
#'   }
#'
#' @details Average monthly price for crude oil in dollars per barrel for 2019 and 2020.
#'
#' @source U.S. Energy Information Administration at https://www.eia.gov/petroleum/data.php#prices
#'
#' @usage data("Crude24")
#' @keywords datasets
"Crude24"

#' Simulated Stock Prices from Four Models
#'
#' Data simulated from Constant, Random Walk, Model #3, and Linear models
#'
#' @format A data frame with 20 observations on the following 6 variables.
#'   \describe{
#'     \item{\code{at}}{Random errors using N(0,0.25)}
#'     \item{\code{Constant}}{Constant model with mean=20}
#'     \item{\code{RWalk}}{Random walk starting at 20}
#'     \item{\code{Model3}}{Model #3 with theta=0.5 and mean=20}
#'     \item{\code{Linear}}{Linear model with intercept=20, slope=0.1}
#'     \item{\code{t}}{Time indicator, starting at t=1}
#'   }
#'
#' @details We simulated stock prices with four different models.  All use the same set of randomly generated errors from a N(0,0.25) distribution.
#'
#' @source Generated from class simulation
#'
#' @usage data("CWalk3Linear")
#' @keywords datasets
"CWalk3Linear"

#' Frazer Computing Sales (Monthly)
#'
#' Monthly sales at Frazer Computing (1993-2020)
#'
#' @format A data frame with 336 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Month}}{Month}
#'     \item{\code{Year}}{Year}
#'     \item{\code{Sales}}{Software units sold}
#'   }
#'
#' @details Frazer Computing is a software company that specializes in programs to support car dealers.  The dataset is a monthly time series on units sold since 1993.
#'
#' @source Thanks to Michael Frazer, founder of Frazer Computing, for supplying the sales data.
#'
#' @usage data("FrazerMonthly")
#' @keywords datasets
"FrazerMonthly"

#' Frazer Computing Sales (Yearly)
#'
#' Yearly sales at Frazer Computing (1993-2020)
#'
#' @format A data frame with 28 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1993 to 2020)}
#'     \item{\code{TotalSales}}{Software units sold}
#'     \item{\code{t}}{Time index (1 to 28)}
#'   }
#'
#' @details Frazer Computing is a software company that specializes in programs to support car dealers.  The dataset is a time series on units sold each year since 1993.
#'
#' @source Thanks to Michael Frazer, founder of Frazer Computing, for supplying the sales data.
#'
#' @usage data("FrazerYearly")
#' @keywords datasets
"FrazerYearly"

#' Golden Gate Bridge Traffic (1976-1980)
#'
#' Monthly traffic (in thousands) over the Golden Gate bridge
#'
#' @format A data frame with 60 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{t}}{Time index (1 to 60)}
#'     \item{\code{traffic}}{Number of vehicles (in thousands)}
#'     \item{\code{Month}}{Numeric code for month (1 to 12)}
#'     \item{\code{Monthyr}}{Month and year coded like \code{Aug76}}
#'   }
#'
#' @details Monthly traffic (in thousands) crossing the Golden Gate bridge near San Francisco from 1976 to 1980.
#'
#' @source ??
#'
#' @usage data("GoldenGate")
#' @keywords datasets
"GoldenGate"

#' Golden Gate Bridge Traffic (1967-1980)
#'
#' Monthly traffic (in thousands) over the Golden Gate bridge over 14 years
#'
#' @format A data frame with 168 observations on the following 5 variables.
#'   \describe{
#'     \item{\code{traffic}}{Number of vehicles (in thousands)}
#'     \item{\code{date}}{Month and year coded like \code{Aug-76}}
#'     \item{\code{t}}{Time index (1 to 168)}
#'     \item{\code{month}}{Numeric code for month (1 to 12)}
#'     \item{\code{year}}{Year (1967 to 1980)}
#'   }
#'
#' @details Monthly traffic (in thousands) crossing the Golden Gate bridge near San Francisco from 1967 to 1980.
#'
#' @source ???
#'
#' @usage data("GoldenGate14")
#' @keywords datasets
"GoldenGate14"

#' Quarterly U.S. Housing Starts (2000-2026)
#'
#' Quarterly U.S. housing starts from 2000 through 2026.
#'
#' @format A data frame with 107 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (2000 to 2026)}
#'     \item{\code{Qtr}}{Code for quarter (1 to 4)}
#'     \item{\code{Starts}}{Housing starts each quarter (in thousands)}
#'   }
#'
#' @details Data give the number of new house starts in the U.S. for each quarter from 2000 to 2026. Missing Q4 of 2026.
#'
#' @source https://www.census.gov/construction/nrc/index.html (New Residential Construction > Housing Units Started > Single-family Units > Not Seasonally Adjusted)
#'
#' @usage data("HouseStarts")
#' @keywords datasets
"HouseStarts"

#' IBM Stock Prices (12 days)
#'
#' Closing price of IBM stock for 12 days
#'
#' @format A data frame with 12 observations on the following variable.
#'   \describe{
#'     \item{\code{Price}}{Closing IBM stock price}
#'   }
#'
#' @details This is a subset of IBM369 with just the first 12 days of daily IBM stock prices starting on May 17, 1961.
#'
#' @source page 526 (first 12 values) from Box/Jenkins "Time Series: Forecasting and Control"
#'
#' @usage data("IBM12")
#' @keywords datasets
"IBM12"

#' IBM Stock Prices (369 days)
#'
#' Closing price of IBM stock for 369 days
#'
#' @format A data frame with 369 observations on the following variable.
#'   \describe{
#'     \item{\code{IBM}}{Closing IBM stock price}
#'   }
#'
#' @details Daily price of IBM stock starting on May 5, 1961.  This is Series B in the Box/Jenkins Time Series book.
#'
#' @source page 526 - Box/Jenkins "Time Series: Forecasting and Control"
#'
#' @usage data("IBM369")
#' @keywords datasets
"IBM369"

#' US Milk Production
#'
#' U.S. Milk Production (monthly 2020-2026)
#'
#' @format A data frame with 82 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (2020-2026)}
#'     \item{\code{Period}}{Month (JAN, FEB, ...)}
#'     \item{\code{Month}}{Month (1, 2, ...)}
#'     \item{\code{Milk}}{Milk production (billions of gallons)}
#'   }
#'
#' @details Monthly milk production in the U.S. from 2020 through 2026.
#'
#' @source Downloaded from the USDA https://quickstats.nass.usda.gov/
#'
#' @usage data("MilkProd")
#' @keywords datasets
"MilkProd"

#' Monthly Traffic over the Peace Bridge (2003-2018)
#'
#' Monthly traffic (in thousands) over the Peace Bridge (2003-2018)
#'
#' @format A data frame with 192 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (2003 to 2018)}
#'     \item{\code{Month}}{Numeric code for the month (1 to 12)}
#'     \item{\code{Traffic}}{Number of vehicles (in thousands)}
#'     \item{\code{t}}{Time index (1 to 192)}
#'   }
#'
#' @details The data record the number of vehicles crossing the Peace Bridge (between the US and Canada near Niagara Falls) each month for 16 years (2003 to 2018).
#'
#' @source https://www.peacebridge.com/index.php/historical-traffic-statistics/yearly-volumes
#'
#' @usage data("PeaceBridge2003")
#' @keywords datasets
"PeaceBridge2003"

#' Monthly Traffic over the Peace Bridge (2012-2015)
#'
#' Monthly traffic (in thousands) over the Peace Bridge (2012-2015)
#'
#' @format A data frame with 48 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (2012 to 2015)}
#'     \item{\code{Month}}{Numeric code for the month (1 to 12)}
#'     \item{\code{Traffic}}{Number of vehicles (in thousands)}
#'     \item{\code{t}}{Time index (1 to 48)}
#'   }
#'
#' @details The data record the number of vehicles crossing the Peace Bridge (between the US and Canada near Niagara Falls) each month for 4 years (2012 to 2015).
#'
#' @source https://www.peacebridge.com/index.php/historical-traffic-statistics/yearly-volumes
#'
#' @usage data("PeaceBridge2012")
#' @keywords datasets
"PeaceBridge2012"

#' Monthly Retail Gas Prices
#'
#' Average retail gas prices in the US (Sept 2022 - Nov 2026)
#'
#' @format A data frame with observations on the following 2 variables.
#'   \describe{
#'     \item{\code{Month}}{Month-Year}
#'     \item{\code{Price}}{Retail gas price in dollars}
#'   }
#'
#' @details Mean monthly price for all grades of gasoline in the United States from September 2022 to November 2026.
#'
#' @source U.S. Energy Information Administration at https://www.eia.gov/petroleum/gasdiesel/
#'
#' @usage data("RetailGas")
#' @keywords datasets
"RetailGas"

#' Monthly Retail Sales (2000-2026)
#'
#' U.S. retail sales (in billions of dollars) from Jan-00 to Sep-26.
#'
#' @format A data frame with observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Time}}{Month-Year (e.g. Jan-2003)}
#'     \item{\code{Sales}}{U.S. Retail sales (in billions)}
#'     \item{\code{Month}}{Coded month (Jan=1 to Dec=12)}
#'     \item{\code{t}}{Time index}
#'   }
#'
#' @details Monthly U.S. retail sales (in billions) from 2000-2026.
#'
#' @source Data from the U.S. Census website at https://www.census.gov/retail/index.html#mrts.
#'
#' @usage data("RetailSales")
#' @keywords datasets
"RetailSales"

#' Monthly Retail Sales (2009-2023)
#'
#' U.S. retail sales (in billions of dollars) from Jan-2009 to Sept-2022.
#'
#' @format A data frame with 178 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Time}}{Month-Year (e.g. Jan-2009)}
#'     \item{\code{Sales}}{U.S. Retail sales (in billions)}
#'     \item{\code{Month}}{Coded month (Jan=1 to Dec=12)}
#'     \item{\code{t}}{Time index (1 to 178)}
#'   }
#'
#' @details Monthly U.S. retail sales (in billions) from 2009-2023.  This differs from RetailSales in that it starts in 2009 and goes through October 2023.
#'
#' @source Data from the U.S. Census website at https://www.census.gov/retail/index.html#mrts.
#'
#' @usage data("RetailSales23")
#' @keywords datasets
"RetailSales23"

#' Arctic Sea Ice (1979-2023)
#'
#' Yearly area and extent of Arctic sea ice measured in September (1979-2023)
#'
#' @format A data frame with 45 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1979 to 2023)}
#'     \item{\code{Extent}}{Extent of the Arctic sea ice (in millions of square km)}
#'     \item{\code{Area}}{Area of the Arctic sea ice (in millions of square km)}
#'     \item{\code{t}}{Time index (1 to 45)}
#'   }
#'
#' @details Extent and area of Arctic sea ice measured in September each year. Extent is measured from the outside perimeter, while area deducts internal regions of open water.  Estimates are made from satellite images.
#'
#' @source Data from https://noaadata.apps.nsidc.org/NOAA/G02135/seaice_analysis/ updated data from
#'
#' Witt, G. (2013) "Using Data from Climate Science to Teach Introductory Statistics," JSE 21:1 available at www.amstat.org/publications/jse/v21n1/witt.pdf
#'
#' @usage data("SeaIce23")
#' @keywords datasets
"SeaIce23"

#' Annual Giving at St. Lawrence University (1996-2023)
#'
#' Yearly value of gifts to St. Lawrence University as recorded by the Development Office.
#'
#' @format A data frame with 28 observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1996-2023)}
#'     \item{\code{t}}{Time index (1 to 28)}
#'     \item{\code{Gifts}}{Total value of annual gifts (in millions)}
#'   }
#'
#' @details The Development Office at St. Lawrence University reports annual giving to the university.  Data were recorded from 1996 through 2023.
#'
#' @source Data obtained from St. Lawrence University, http://www.stlawu.edu
#'
#' @usage data("SLUGifts")
#' @keywords datasets
"SLUGifts"

#' StatKey Users Fall 2024
#'
#' Daily StatKey sessions (9/1/2024 to 12/7/2024)
#'
#' @format A data frame with 98 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Date}}{Day with format mm/dd/yyyy}
#'     \item{\code{Users}}{Number of StatKey users}
#'     \item{\code{t}}{Time index 1 to 98}
#'     \item{\code{Day}}{Day coded as Sun, Mon, Tue, Wed, Thu, Fri, or Sat}
#'   }
#'
#' @details Daily sessions of the online StatKey software (lock5stat.com/StatKey) for 14 weeks during the fall semester of 2024.
#'
#' @source Data obtained via Google Analytics by the StatKey developers.
#'
#' @usage data("StatKeyF2024")
#' @keywords datasets
"StatKeyF2024"

#' StatKey Users
#'
#' Daily StatKey users (1/13/2019 to 4/27/2019)
#'
#' @format A data frame with 105 observations on the following 2 variables.
#'   \describe{
#'     \item{\code{Date}}{Day with format mm/dd/yyyy}
#'     \item{\code{Users}}{Number of StatKey users}
#'   }
#'
#' @details Daily users of the online StatKey software (lock5stat.com/StatKey) for 15 weeks (1/13/2019 to 4/27/2019) during the spring semester of 2019.
#'
#' @source Data obtained via Google Analytics by the StatKey developers.
#'
#' @usage data("StatKeyS2019")
#' @keywords datasets
"StatKeyS2019"

#' StatKey Users
#'
#' Daily StatKey users (1/4/2021 to 4/3/2021)
#'
#' @format A data frame with 105 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Date}}{Day with format mm/dd/yyyy}
#'     \item{\code{Users}}{Number of StatKey users}
#'     \item{\code{Day}}{Day coded as Su, M, Tu, W, Th, F, or Sa}
#'     \item{\code{t}}{Time index 1 to 91}
#'   }
#'
#' @details Daily users of the online StatKey software (lock5stat.com/StatKey) for 13 weeks (1/4/2021 to 4/3/2021) during the spring semester of 2021.
#'
#' @source Data obtained via Google Analytics by the StatKey developers.
#'
#' @usage data("StatKeyS2021")
#' @keywords datasets
"StatKeyS2021"

#' StatKey Sessions
#'
#' Daily StatKey sessions (1/22/2023 to 4/29/2022)
#'
#' @format A data frame with 98 observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Date}}{Day with format mm/dd/yyyy}
#'     \item{\code{Users}}{Number of StatKey sessions}
#'     \item{\code{t}}{Time index 1 to 98}
#'     \item{\code{Day}}{Day coded as Sun, Mon, Tue, Wed, Thu, Fri, or Sat}
#'   }
#'
#' @details Daily sessions of the online StatKey software (lock5stat.com/StatKey) for 14 weeks during the spring semester of 2023.
#'
#' @source Data obtained via Google Analytics by the StatKey developers.
#'
#' @usage data("StatKeyS2023")
#' @keywords datasets
"StatKeyS2023"

#' St. Lawrence County COVID-19 Cases
#'
#' Cumulative and daily positive COVID-19 cases and deaths, starting 3/22/2020
#'
#' @format A data frame with 285 observations on the following 5 variables.
#'   \describe{
#'     \item{\code{Date}}{Date in mm/dd format}
#'     \item{\code{CumPositive}}{Cumulative positive COVID-19 cases}
#'     \item{\code{DayPositive}}{New positive COVID-19 cases reported that day}
#'     \item{\code{CumDeath}}{Cumulative COVID-19 deaths}
#'     \item{\code{DayDeath}}{New COVID-19 deaths reported that day}
#'   }
#'
#' @details Counts of positive cases (daily and cumulative) and deaths (cumulative and daily) due to COVID-19 in St. Lawrence county.
#'
#' @source Data extracted from county level COVID-19 data maintained by the NY Times at https://raw.githubusercontent.com/nytimes/covid-19-data/master/us-counties.csv.
#'
#' @usage data("StLCovid")
#' @keywords datasets
"StLCovid"

#' Super Bowl Scores
#'
#' Winner's and loser's score and margin of victory for Super Bowls from 1967 to 2026
#'
#' @format A data frame with observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1967 to 2026)}
#'     \item{\code{Winner}}{Points scored by the winning team}
#'     \item{\code{Loser}}{Points scored by the losing team}
#'     \item{\code{Diff}}{Margin of victory (winner - loser)}
#'   }
#'
#' @details Scores from past Super Bowl (American football) games. For the years 1967 to 2026, the dataset has the winning and losing scores as well as the margin of victory.
#'
#' @source Scores are available at lots of online sources, such as https://www.pro-football-reference.com/super-bowl/
#'
#' @usage data("SuperBowl")
#' @keywords datasets
"SuperBowl"

#' U.S. Beer Production (Quarterly)
#'
#' Quarterly U.S. Beer production from 1990 to 2026.
#'
#' @format A data frame with observations on the following 3 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1990 to 2026)}
#'     \item{\code{Qtr}}{Quarter (coded as 1, 2, 3, or 4)}
#'     \item{\code{Beer}}{U.S. beer production (in millions of barrels)}
#'   }
#'
#' @details Quarterly production of beer in the United States from 1990 to 2026.
#'
#' @source Data obtained from the U.S. Alcohol and Tobacco Tax and Trade Bureau https://www.ttb.gov/beer/beer-stats.shtml
#'
#' @usage data("USBeer")
#' @keywords datasets
"USBeer"

#' US COVID-19 (Daily)
#'
#' Daily cases and deaths in the US due to COVID-19 (2/1/2020 to 1/31/2021)
#'
#' @format A data frame with 366 observations on the following 6 variables.
#'   \describe{
#'     \item{\code{Date}}{Date in yyyy-mm-dd format}
#'     \item{\code{CumCases}}{Cumulative positive cases}
#'     \item{\code{CumDeaths}}{Cumulative deaths}
#'     \item{\code{t}}{Time index (1 to 366)}
#'     \item{\code{Cases}}{New daily positive cases}
#'     \item{\code{Deaths}}{New daily deaths}
#'   }
#'
#' @details Daily new and cumulative cases and deaths due to COVID-19 in the United States for one year (2/1/2020 to 1/31/2021).
#'
#' @source Data downloaded from the NY Times github site https://github.com/nytimes/covid-19-data
#'
#' @usage data("USCovid")
#' @keywords datasets
"USCovid"

#' U.S. Vehicle Registrations (Yearly 1948-2024)
#'
#' Yearly count of number of motor vehicles registered in the U.S. (1948 - 2024)
#'
#' @format A data frame with observations on the following 2 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1948 - 2024)}
#'     \item{\code{Vehicles}}{Number of registered motor vehicles (in millions)}
#'   }
#'
#' @details The dataset has the number of motor vehicles (in millions) registered in the United States for each year from 1948 to 2024.
#'
#' @source For recent years used Google public data (https://www.google.com/publicdata/explore?ds=gb66jodhlsaab_) to access data from the Office of Highway Policy Information, https://www.fhwa.dot.gov/policyinformation/index.cfm.  Also from https://www.fhwa.dot.gov/policyinformation/statistics/2019/mv1.cfm
#'
#' @usage data("USVehicles")
#' @keywords datasets
"USVehicles"

#' Average Hourly Wage (1972-2025)
#'
#' Yearly data (1972-2025) on the average hourly wage for workers in three employment sectors: Durable goods, Wholesale sales, and retail sales
#'
#' @format A data frame with observations on the following 4 variables.
#'   \describe{
#'     \item{\code{Year}}{Year (1972 to 2025)}
#'     \item{\code{Durable}}{Average hourly wage (in dollars) for workers in the durable goods sector}
#'     \item{\code{Wholesale}}{Average hourly wage (in dollars) for workers in the wholesale sales sector}
#'     \item{\code{Retail}}{Average hourly wage (in dollars) for workers in the retail sales sector}
#'   }
#'
#' @details The dataset gives the average hourly wages each year for non-supervisory workers in three sectors of employment: durable goods, wholesale sales, and retail sales.
#'
#' @source Data obtained from the Bureau of Labor Statistics at https://data.bls.gov/PDQWeb/ce
#'
#' @usage data("Wages")
#' @keywords datasets
"Wages"
