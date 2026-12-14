package flights

import scala.annotation.tailrec

object Router:

  def buildNetwork(flights: List[Flight]): Network =
    flights.groupBy(_.from)

  def toRoute(flights: List[Flight]): Route =
    val totalDist = flights.map(_.distanceKm).sum
    val totalCost = flights.map(_.costEur).sum
    val totalDuration = flights.map(_.durationMin).sum

    Route(flights, totalDist, totalCost, totalDuration)

  def findBestRoute(
                     network: Network,
                     start: City,
                     goal: City,
                     weight: Flight => Double
                   ): Either[FlightError, Route] =
    @tailrec
    def search(frontier: List[Path], visited: Set[City]): Either[FlightError, Route] =
      frontier match
        case Nil =>
          Left(FlightError.RouteNotFound(start, goal))

        case currentPath :: remainingPaths =>
          val currentCity = currentPath.last.to

          if currentCity == goal then
            Right(toRoute(currentPath))
          else if visited.contains(currentCity) then
            search(remainingPaths, visited)
          else
            val nextFlights = network.getOrElse(currentCity, Nil)
            val newPaths = nextFlights.map(f => currentPath :+ f)
            val updatedFrontier = (remainingPaths ++ newPaths).sortBy(_.map(weight).sum)
            search(updatedFrontier, visited + currentCity)

    if start == goal then
      Left(FlightError.SameOriginAndDestination(start))
    else
      val initialPaths = network.getOrElse(start, Nil).map(flight => List(flight)).sortBy(_.map(weight).sum)
      search(initialPaths, Set(start))
