package loyalty


object Main:
    val DefaultFilePath = "data/variant_02_cafe_loyalty_card.csv"

    @main def runLoyaltyPipeline(args: String*): Unit =
        val csvPath = args.headOption.getOrElse(DefaultFilePath)

        println("=" * 70)
        println("RAILWAY PIPELINE OF CAFE LOYALTY CARD (Variant 02)")
        println("=" * 70)
        
        println(s"\nProcessing CSV file: $csvPath")

        Parser.parseFile(csvPath) match
            case Left(fileError) =>
                println(s"\nError reading file: $fileError")

            case Right((parseErrors, validEvents)) =>
                val totalRows = parseErrors.size + validEvents.size
                val errorBreakdown = parseErrors.groupBy(_.errorType).view.mapValues(_.size).toMap

                println("\nPARSING CSV RESULTS:")
                println(s"Total rows processed: $totalRows")
                println(s"Valid events (Right): ${validEvents.size}")
                println(s"Rejected rows (Left): ${parseErrors.size}")

                errorBreakdown.toSeq.sortBy(-_._2).foreach {
                    case (errType, count) =>
                        println(f" - $errType%-18s : $count")
                }

                println("\nExamples of the first 5 rejected rows:")
                parseErrors.take(5).foreach(err => println(s" - ${err.formatMessage}"))

                val report = LoyaltyService.processEventsWithAudit(validEvents)
                val state = report.finalState

                println("\n" + "=" * 70)
                println("FINAL SYSTEM STATE & ANALYTICS:")
                println("=" * 70)
                println(s"Current points balance: ${LoyaltyService.currentBalance(state)} pts")
                println(s"Total free drinks: ${LoyaltyService.totalFreeDrinks(state)}")

                val top3Formatted = LoyaltyService.top3Checks(state).map(c => f"$c%.2f").mkString(", ")

                println(s"Top-3 largest checks:   $top3Formatted UAH")
                println("-" * 70)
                println("INVARIANT CHECK (forbid_redeem_exceeds_balance):")
                println(s" - Blocked overdraft attempts (REDEEM > balance): ${report.rejectedRedemptions}")
                println(s" - Non-negative balance invariant preserved: ${state.balance >= 0} (balance = ${state.balance})")
                println("=" * 70)