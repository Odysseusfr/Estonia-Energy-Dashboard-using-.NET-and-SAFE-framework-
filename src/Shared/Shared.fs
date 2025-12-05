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


type IDojoApi = {
    GetEnergy: unit -> EnergyPricePoint Async
    GetEnergyRange: string -> string -> EnergyPricePoint array Async
    GetSystemLatest: unit -> SystemStatusPoint Async
}