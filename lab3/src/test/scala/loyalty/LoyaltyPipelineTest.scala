package loyalty

import org.scalatest.funsuite.AnyFunSuite
import loyalty.LoyaltyEvent.*
import loyalty.LogError.*

class LoyaltyPipelineTest extends AnyFunSuite:
    test("1. Парсинг валідних CSV-рядків, згортка стану та розрахунок Топ-3 чеків") {
        val rawLines = List(
            "EARN,125.50,,,",           // +12 балів (чек 125.50)
            "EARN,340.00,,,",           // +34 бали  (чек 340.00, баланс = 46)
            "BIRTHDAY_BONUS,100,,,",    // +100 балів (баланс = 146)
            "REDEEM,60,,,",             // -60 балів за 1 напій (баланс = 86, напоїв = 1)
            "EARN,210.75,,,",           // +21 бал   (чек 210.75, баланс = 107)
            "REDEEM,45,,,",             // -45 балів за 1 напій (баланс = 62, напоїв = 2)
            "EARN,780.20,,,",           // +78 балів (чек 780.20, баланс = 140)
            "EXPIRE,40,,,"              // -40 балів згоріло (баланс = 100)
        )

        val (parseErrors, events) = Parser.parseBatch(rawLines)

        assert(parseErrors.isEmpty)
        assert(events.size == 8)

        val result = LoyaltyService.processEvents(events)
        assert(result.isRight)

        result.foreach { finalState =>
            assert(LoyaltyService.currentBalance(finalState) == 100)
            assert(LoyaltyService.totalFreeDrinks(finalState) == 2)
            assert(
                LoyaltyService.top3Checks(finalState) == List(
                BigDecimal("780.20"),
                BigDecimal("340.00"),
                BigDecimal("210.75")
                )
            )
        }
    }

    test("2. Реальний фрагмент з CSV та інтеграція з повним файлом") {
        val realCsvSnippet = List(
            "REDEEM,167,,,",         // Відхилено інваріантом (баланс 0 < 167) -> баланс 0
            "EARN,504.21,,,",        // +50 балів -> баланс 50
            "REDEEM,226,,,",         // Відхилено інваріантом (баланс 50 < 226) -> баланс 50
            "BIRTHDAY_BONUS,349,,,", // +349 балів -> баланс 399
            "EXPIRE,275,,,",         // -275 балів -> баланс 124
            "REDEEM,157,,,",         // Відхилено інваріантом (баланс 124 < 157) -> баланс 124
            "EXPIRE,183,,,",         // -183 бали (згорає до 0) -> баланс 0
            "EARN,413.53,,,",        // +41 бал -> баланс 41
            "EARN,115.12,,,",        // +11 балів -> баланс 52
            "REDEEM,302,,,",         // Відхилено інваріантом (52 < 302) -> баланс 52
            "EARN,455.22,,,",        // +45 балів -> баланс 97
            "EARN,506.27,,,",        // +50 балів -> баланс 147
            "BIRTHDAY_BONUS,351,,,", // +351 бал -> баланс 498
            "EARN,497.52,,,",        // +49 балів -> баланс 547
            "EXPIRE,58,,,",          // -58 балів -> баланс 489
            "BIRTHDAY_BONUS,378,,,", // +378 балів -> баланс 867
            "BIRTHDAY_BONUS,162,,,", // +162 балів -> баланс 1029
            "REDEEM,72,,,",          // -72 бали (напоїв = 1) -> баланс 957
            "EXPIRE,270,,,"          // -270 балів -> баланс 687
        )

        val (parseErrors, validEvents) = Parser.parseBatch(realCsvSnippet)
        assert(parseErrors.isEmpty)
        assert(validEvents.size == 19)

        val report = LoyaltyService.processEventsWithAudit(validEvents)
        assert(report.finalState.balance == 687)
        assert(report.finalState.freeDrinksCount == 1)
        assert(report.rejectedRedemptions == 4)
        assert(
            LoyaltyService.top3Checks(report.finalState) == List(
                BigDecimal("506.27"),
                BigDecimal("504.21"),
                BigDecimal("497.52")
            )
        )
    }

    test("3. Граничні випадки парсера: відхилення пошкоджених рядків CSV у Left без винятків") {
        val corruptedLines = List(
            "EARN,504.21",            // 1. column_count (truncate — лише 2 колонки замість 5)
            "EARN,504.21,,,,EXTRA",   // 2. column_count (extra_column — 6 колонок)
            ",167,,,",                // 3. empty_event (порожній код події)
            "NOT_AN_EVENT,167,,,",    // 4. unknown_event (невідомий код)
            "EARN,-100.00,,,",        // 5. type_money_non_positive (від'ємна сума)
            "EARN,NaN,,,",            // 6. type_money_malformed (NaN)
            "EARN,12,34,,,",          // 7. кома всередині числа ламає кількість колонок або формат
            "EARN,20.00,,,",          // 8. поза діапазоном контракту [45.00 .. 850.00]
            "REDEEM,0,,,",            // 9. type_positive_int_violation (0 балів)
            "REDEEM,3.5,,,",          // 10. type_int_malformed (дробове число замість Int)
            "REDEEM,10,,,",           // 11. поза діапазоном контракту REDEEM [40 .. 350]
            "BIRTHDAY_BONUS,600,,,"   // 12. поза діапазоном контракту BIRTHDAY_BONUS [80 .. 500]
        )

        val (errors, valid) = Parser.parseBatch(corruptedLines)

        assert(valid.isEmpty)
        assert(errors.size == corruptedLines.size)

        assert(errors(0).isInstanceOf[MalformedRow])
        assert(errors(2).isInstanceOf[MalformedRow])
        assert(errors(3) == UnknownEvent(5, "NOT_AN_EVENT"))
        assert(errors(4).isInstanceOf[InvalidAmount])
        assert(errors(5).isInstanceOf[InvalidAmount])
        assert(errors(8).isInstanceOf[InvalidQuantity])
    }

    test("4. Граничний випадок інваріанта: заборона списання балів більше поточного балансу (Овердрафт)") {
        val (_, events) = Parser.parseBatch(
            List(
                "EARN,450.00,,,", // +45 балів
                "REDEEM,100,,,"   // Спроба списати 100 балів при балансі 45!
            )
        )

        val strictResult = LoyaltyService.processEvents(events)
        assert(strictResult == Left(InsufficientPoints(available = 45, requested = 100)))

        val auditReport = LoyaltyService.processEventsWithAudit(events)
        assert(auditReport.finalState.balance == 45)
        assert(auditReport.finalState.freeDrinksCount == 0)
        assert(auditReport.rejectedRedemptions == 1)
    }

    test("5. Перевірка повного журналу variant_02_cafe_loyalty_card.csv") {
        val csvFile = new java.io.File("data/variant_02_cafe_loyalty_card.csv")

        if csvFile.exists() then
            val parsed = Parser.parseFile(csvFile.getPath)
            assert(parsed.isRight)

            parsed.foreach { case (parseErrors, validEvents) =>
                assert(validEvents.size == 475098)
                assert(parseErrors.size == 24902)

                val report = LoyaltyService.processEventsWithAudit(validEvents)
                assert(report.finalState.balance >= 0)
                assert(report.finalState.topChecks.size == 3)
            }
    }