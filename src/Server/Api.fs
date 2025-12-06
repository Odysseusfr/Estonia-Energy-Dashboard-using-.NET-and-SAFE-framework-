module Api

open DataAccess
open FSharp.Data.UnitSystems.SI.UnitNames
open Shared

let getEnergy () = async {
    let! price = Energy.getCurrentEnergyPrice ()
    return price
}

let getEnergyRange (startIso: string) (endIso: string) = async {
    let! series = Energy.getEnergyPriceRange startIso endIso
    return series
}

let getSystemLatest () = Energy.getSystemLatest ()

let getWeatherForecastTallinn () = async {
    let! forecast = Weather.getWeatherForecastTallinn ()
    return forecast
}

let dojoApi : IDojoApi =
    {
        GetEnergy = getEnergy
        GetEnergyRange = getEnergyRange
        GetSystemLatest = getSystemLatest
        GetTallinnWeatherForecast = getWeatherForecastTallinn
    }