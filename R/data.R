#' Tetouan Power Consumption Data
#'
#' Electricity consumption and weather measurements recorded at
#' 10-minute intervals in three zones of Tetouan, Morocco.
#'
#' @format A data frame with 13,906 rows and 9 variables:
#' \describe{
#'   \item{Datetime}{Date and time of the observation.}
#'   \item{Temperature}{Ambient temperature.}
#'   \item{Humidity}{Relative humidity.}
#'   \item{WindSpeed}{Wind speed.}
#'   \item{GeneralDiffuseFlows}{General diffuse solar radiation.}
#'   \item{DiffuseFlows}{Diffuse solar radiation.}
#'   \item{PowerConsumption_Zone1}{Electricity consumption in Zone 1.}
#'   \item{PowerConsumption_Zone2}{Electricity consumption in Zone 2.}
#'   \item{PowerConsumption_Zone3}{Electricity consumption in Zone 3.}
#' }
#'
#' @source UCI Machine Learning Repository, Tetouan City Power
#'   Consumption dataset.
"power_consumption"


#' Steel Industry Energy Consumption Data
#'
#' Energy consumption and production-related measurements recorded at
#' 15-minute intervals during 2018 at a steel production facility in
#' South Korea.
#'
#' @format A data frame with 35,040 rows and 11 variables:
#' \describe{
#'   \item{date}{Date and time of the observation.}
#'   \item{Usage_kWh}{Electricity consumption in kilowatt-hours.}
#'   \item{Lagging_Current_Reactive.Power_kVarh}{Lagging reactive power.}
#'   \item{Leading_Current_Reactive_Power_kVarh}{Leading reactive power.}
#'   \item{CO2.tCO2.}{Carbon dioxide emissions.}
#'   \item{Lagging_Current_Power_Factor}{Lagging current power factor.}
#'   \item{Leading_Current_Power_Factor}{Leading current power factor.}
#'   \item{NSM}{Number of seconds since midnight.}
#'   \item{WeekStatus}{Weekday or weekend category.}
#'   \item{Day_of_week}{Day of the week.}
#'   \item{Load_Type}{Electricity load category.}
#' }
#'
#' @source UCI Machine Learning Repository, Steel Industry Energy
#'   Consumption dataset.
"steel_industry"
