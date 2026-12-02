package flights

type City = String
type Network = Map[City, List[Flight]]
type Path = List[Flight]

enum FlightError:
  case InvalidRow(raw: String)
  case InvalidNumber(raw: String)
  case NegativeDistance(value: Double)
  case NegativeCost(value: Double)
  case SameOriginAndDestination(city: City)
  case RouteNotFound(from: City, to: City)

final case class Flight(
                         id: String,
                         from: City,
                         to: City,
                         distanceKm: Double,
                         costEur: Double
                       )

final case class Route(
                        flights: List[Flight],
                        totalDistance: Double,
                        totalCost: Double
                      )

final case class RouteReport(
                              totalFlights: Int,
                              busiestCity: Option[City],
                              expensiveFlights: List[Flight]
                            )
