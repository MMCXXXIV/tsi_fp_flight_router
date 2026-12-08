package flights

object Analyzer:

  def analyze(flights: List[Flight], priceThreshold: Double): RouteReport =
    val total = flights.size
    val expensive = flights
      .filter(_.costEur > priceThreshold)
      .sortBy(-_.costEur)

    val busiestCity: Option[City] = flights
      .groupBy(_.from)
      .maxByOption((_, list) => list.size)
      .map((city, _) => city)


    RouteReport(total, busiestCity, expensive)

  def averageCost(flights: List[Flight]): Option[Double] =
    if flights.isEmpty then None else Some(flights.map(_.costEur).sum / flights.size)
