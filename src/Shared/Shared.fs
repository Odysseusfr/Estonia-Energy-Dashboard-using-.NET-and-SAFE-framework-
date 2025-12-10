namespace Shared
module Route =
    let builder = sprintf "/api/%s/%s"

type EnergyPricePoint = {
    Time : string
    DisplayDate : string
    Area : string
    PriceEurPerMWh : float
}

type SystemStatusPoint = {
    Time: string
    Production: float
    Consumption: float
    Losses: float option
    Frequency: float option
    SystemBalance: float option
    AcBalance: float option
    ProductionRenewable: float option
    SolarEnergyProduction: float option
}

type WeatherForecastPoint = {
    Time : string
    DisplayDate : string
    Temperature : float option
}

type CorrelatedPoint = {
    Time : string
    DisplayDate : string
    Price : float option
    Temperature : float option
}

type IDojoApi = {
    GetEnergy: unit -> Async<EnergyPricePoint>
    GetEnergyRange: string -> string -> Async<EnergyPricePoint array>
    GetSystemLatest: unit -> Async<SystemStatusPoint>
    GetTallinnWeatherHistory: string -> string -> Async<WeatherForecastPoint array>
}
