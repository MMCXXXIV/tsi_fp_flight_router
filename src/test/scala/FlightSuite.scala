package flights

class FlightSuite extends munit.FunSuite:

  val sampleFlights: List[Flight] = List(
    Flight("BT101", "RIX", "VNO", 295.0, 35.0, 50),
    Flight("LO772", "VNO", "WAW", 390.0, 40.0, 65),
    Flight("LO381", "WAW", "FRA", 890.0, 45.0, 105),
    Flight("BT211", "RIX", "BER", 845.0, 135.0, 150),
    Flight("LH193", "BER", "FRA", 430.0, 95.0, 75),
    Flight("BT131", "RIX", "CPH", 725.0, 110.0, 80),
    Flight("SK635", "CPH", "FRA", 680.0, 140.0, 85),
    Flight("LH194", "FRA", "BER", 430.0, 95.0, 75),
    Flight("BT212", "BER", "RIX", 845.0, 125.0, 140)
  )

  val network: Network = Router.buildNetwork(sampleFlights)

  // --- Parser Tests ---
  test("Parser parses a valid 6-column CSV line"):
    val result = Parser.parseLine("BT101, RIX, VNO, 295.0, 35.0, 50")
    assertEquals(result, Right(Flight("BT101", "RIX", "VNO", 295.0, 35.0, 50)))

  test("Parser rejects negative distance, negative duration, and same origin/destination"):
    assertEquals(
      Parser.parseLine("BT101, RIX, VNO, -50.0, 35.0, 50"),
      Left(FlightError.NegativeDistance(-50.0))
    )
    assertEquals(
      Parser.parseLine("BT101, RIX, VNO, 295.0, 35.0, -15"),
      Left(FlightError.NegativeDuration(-15))
    )
    assertEquals(
      Parser.parseLine("BAD01, RIX, RIX, 100.0, 20.0, 30"),
      Left(FlightError.SameOriginAndDestination("RIX"))
    )

  test("Parser.parseAll separates invalid rows from valid flights"):
    val lines = List(
      "BT101, RIX, VNO, 295.0, 35.0, 50",
      "BAD_ROW, RIX",
      "BT102, VNO, BER, 820.0, 60.0, 105"
    )
    val (errors, flights) = Parser.parseAll(lines)
    assertEquals(errors.size, 1)
    assertEquals(flights.size, 2)

  // --- Router Tests ---
  test("Router finds cheapest route (RIX -> VNO -> WAW -> FRA)"):
    val result = Router.findBestRoute(network, "RIX", "FRA", _.costEur)
    assertEquals(result.map(_.flights.map(_.id)), Right(List("BT101", "LO772", "LO381")))
    assertEquals(result.map(_.totalCost), Right(120.0))

  test("Router finds shortest route by distance (RIX -> BER -> FRA)"):
    val result = Router.findBestRoute(network, "RIX", "FRA", _.distanceKm)
    assertEquals(result.map(_.flights.map(_.id)), Right(List("BT211", "LH193")))
    assertEquals(result.map(_.totalDistance), Right(1275.0))

  test("Router finds fastest route by duration (RIX -> CPH -> FRA)"):
    val result = Router.findBestRoute(network, "RIX", "FRA", _.durationMin)
    assertEquals(result.map(_.flights.map(_.id)), Right(List("BT131", "SK635")))
    assertEquals(result.map(_.totalDurationMin), Right(165))

  test("Router finds return route and avoids infinite loops on unreachable cities"):
    val returnTrip = Router.findBestRoute(network, "FRA", "RIX", _.costEur)
    assertEquals(returnTrip.map(_.flights.map(_.id)), Right(List("LH194", "BT212")))
    assertEquals(returnTrip.map(_.totalCost), Right(220.0))

    // Network has cycles (RIX <-> BER), so this confirms `visited` prevents infinite recursion
    val unreachable = Router.findBestRoute(network, "RIX", "MAD", _.costEur)
    assertEquals(unreachable, Left(FlightError.RouteNotFound("RIX", "MAD")))

  // --- Analyzer Tests ---
  test("Analyzer builds RouteReport with busiest hub and priceThreshold filter"):
    val report = Analyzer.analyze(sampleFlights, priceThreshold = 100.0)
    assertEquals(report.totalFlights, 9)
    assertEquals(report.busiestCity, Some("RIX"))
    assertEquals(
      report.expensiveFlights.map(_.id),
      List("SK635", "BT211", "BT212", "BT131") // Sorted from €140 down to €110
    )

  test("Analyzer.averageCost computes mean price and returns None for empty input"):
    val twoFlights = List(
      Flight("F1", "RIX", "BER", 845.0, 100.0, 150),
      Flight("F2", "BER", "FRA", 430.0, 200.0, 75)
    )
    assertEquals(Analyzer.averageCost(twoFlights), Some(150.0))
    assertEquals(Analyzer.averageCost(Nil), None)
