namespace Shared
module Route =
    let builder = sprintf "/api/%s/%s"

type EnergyPricePoint = {
    Time: string              // <-- string, pas DateTime
    PriceEurPerMWh: float
    Area: string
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
    Time: string
    Temperature: float option
}

type IDojoApi = {
    GetEnergy: unit -> Async<EnergyPricePoint>
    GetEnergyRange: string -> string -> Async<EnergyPricePoint array>
    GetSystemLatest: unit -> Async<SystemStatusPoint>
    GetTallinnWeatherForecast: unit -> Async<WeatherForecastPoint array>
}