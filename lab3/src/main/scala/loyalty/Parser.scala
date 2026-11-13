package loyalty

import scala.io.Source
import scala.util.Using
import loyalty.LoyaltyEvent.*
import loyalty.LogError.* 


object Parser:
    val ExpectedColumns: Int = 5

    def parseLine(rowNum: Int, line: String): Either[LogError, LoyaltyEvent] = 
        val cols = line.split(",", -1).map(_.trim)

        if cols.length != ExpectedColumns then
            Left(MalformedRow(rowNum, line, s"Expected $ExpectedColumns columns, but got ${cols.length}"))
        else
            val eventCode = cols(0)
            val p1Raw = cols(1)
            val hasUnexpectedData = cols(2).nonEmpty || cols(3).nonEmpty || cols(4).nonEmpty

            if eventCode.isEmpty then
                Left(MalformedRow(rowNum, line, "Event code is empty"))
            else if hasUnexpectedData then
                Left(MalformedRow(rowNum, line, "Columns p2, p3, p4 must be empty"))
            else
                eventCode match
                    case "EARN" =>
                        for
                            receipt <- ReceiptAmount.fromString(rowNum, p1Raw)
                        yield PointsEarned(receipt)
                    
                    case "REDEEM" =>
                        for
                            pts <- Points.fromString(rowNum, p1Raw, min = 40, max = 350)
                        yield PointsRedeemed(pts, drinksCount = 1)

                    case "BIRTHDAY_BONUS" =>
                        for
                            pts <- Points.fromString(rowNum, p1Raw, min = 80, max = 500)
                        yield BirthdayBonus(pts)
                    
                    case "EXPIRE" =>
                        for
                            pts <- Points.fromString(rowNum, p1Raw, min = 15, max = 280)
                        yield InactivityPenalty(pts)

                    case unknown =>
                        Left(UnknownEvent(rowNum, unknown))
    
    def parseBatch(lines: List[String], startLineIndex: Int = 2): (List[LogError], List[LoyaltyEvent]) =
        lines.zipWithIndex.partitionMap { 
            case (line, idx) => 
                parseLine(startLineIndex + idx, line)
        }
    
    def parseFile(filePath: String): Either[String, (List[LogError], List[LoyaltyEvent])] =
        Using(Source.fromFile(filePath, "UTF-8")) {
            source =>
                val dataLines = source.getLines().drop(1).toList
                parseBatch(dataLines)
        }.toEither.left.map(ex => s"Error reading file '$filePath': ${ex.getMessage}")
