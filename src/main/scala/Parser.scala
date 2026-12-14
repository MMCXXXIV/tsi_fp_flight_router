package flights

object Parser:

  def parseLine(line: String): Either[FlightError, Flight] =
    val parts = line.split(",").map(_.trim).toList

    parts match
      case id :: from :: to :: distStr :: costStr :: durStr :: Nil =>
        for
          _ <- Either.cond(id.nonEmpty && from.nonEmpty && to.nonEmpty, (), FlightError.InvalidRow(line))
          _ <- Either.cond(from != to, (), FlightError.SameOriginAndDestination(from))
          dist <- distStr.toDoubleOption.toRight(FlightError.InvalidNumber(distStr))
          _ <- Either.cond(dist > 0, (), FlightError.NegativeDistance(dist))
          cost <- costStr.toDoubleOption.toRight(FlightError.InvalidNumber(costStr))
          _ <- Either.cond(cost > 0, (), FlightError.NegativeCost(cost))
          dur <- durStr.toIntOption.toRight(FlightError.InvalidNumber(durStr))
          _ <- Either.cond(dur > 0, (), FlightError.NegativeDuration(dur))
        yield Flight(id, from, to, dist, cost, dur)

      case _ =>
        Left(FlightError.InvalidRow(line))

  def parseAll(lines: List[String]): (List[FlightError], List[Flight]) =
    lines.map(parseLine).partitionMap(identity)