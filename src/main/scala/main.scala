package flights

import scala.io.Source
import scala.util.Using

def readCsvLines(path: String): Either[String, List[String]] =
  Using(Source.fromFile(path)) { source =>
    source
      .getLines()
      .drop(1)
      .filter(_.trim.nonEmpty)
      .toList
  }.toEither.left.map(err => s"Failed to read '$path': ${err.getMessage}")

@main def run(): Unit =
  readCsvLines("data/flights.csv") match
    case Left(fileError) =>
      println(s"[Error] $fileError")

    case Right(rawCsvLines) =>
      val (errors, flights) = Parser.parseAll(rawCsvLines)
      println(s"Parsed ${flights.size} valid flights, skipped ${errors.size} invalid rows:")
      errors.foreach(err => println(s"  [Warning] $err"))
      
      val network = Router.buildNetwork(flights)
      
      val cheapest = Router.findBestRoute(network, "RIX", "FRA", _.costEur)
      val shortest = Router.findBestRoute(network, "RIX", "FRA", _.distanceKm)
      val fastest = Router.findBestRoute(network, "RIX", "FRA", _.durationMin)

      println("--- Route Search: Report ---")
      printRoute("Cheapest route", cheapest)
      printRoute("Shortest route", shortest)
      printRoute("Fastest route ", fastest)
      
      val report = Analyzer.analyze(flights, priceThreshold = 80.0)
      val avgCost = Analyzer.averageCost(flights)

      println("\n--- Network Report ---")
      println(s"Total valid flights: ${report.totalFlights}")
      println(s"Busiest departure hub: ${report.busiestCity.getOrElse("None")}")
      println(s"Average ticket cost: ${avgCost.map(c => f"€$c%.2f").getOrElse("N/A")}")
      println(s"Flights over €80: ${report.expensiveFlights.map(_.id).mkString(", ")}")

def printRoute(label: String, result: Either[FlightError, Route]): Unit =
  result match
    case Right(route) =>
      val pathStr = route.flights.map(flight => s"${flight.from}->${flight.to} (${flight.id})").mkString(" -> ")
      println(f"$label: $pathStr | Total: €${route.totalCost}%.2f, ${route.totalDistance}%.0f km, ${route.totalDurationMin} min")
    case Left(error) =>
      println(s"$label: No route available ($error)")
