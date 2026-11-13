package loyalty

import scala.util.Try


final case class ReceiptAmount private (value: BigDecimal):
    override def toString: String = f"$value%.2f UAH"


object ReceiptAmount:
    val MinAmount: BigDecimal = BigDecimal("45.00")
    val MaxAmount: BigDecimal = BigDecimal("850.00")

    private val DecimalPattern = """^-?\d+(\.\d{1,2})?$""".r

    def fromString(row: Int, raw: String): Either[LogError.InvalidAmount, ReceiptAmount] =
        val trimmed = raw.trim
        if !DecimalPattern.matches(trimmed) then
            Left(LogError.InvalidAmount(row, raw, "Value is not a valid amount format"))
            else
                Try(BigDecimal(trimmed)).toOption match
                    case None =>
                        Left(LogError.InvalidAmount(row, raw, "Error parsing BigDecimal amount"))
                    case Some(num) if num <= BigDecimal(0) =>
                        Left(LogError.InvalidAmount(row, raw, s"Check amount must be positive, but got: $num"))
                    case Some(num) if num < MinAmount || num > MaxAmount =>
                        Left(LogError.InvalidAmount(row, raw, s"Check amount must be between $MinAmount and $MaxAmount, but got: $num"))
                    case Some(validNum) =>
                        Right(new ReceiptAmount(validNum.setScale(2, BigDecimal.RoundingMode.HALF_UP))) 


final case class Points private (value: Int):
    override def toString: String = s"$value pts"


object Points:
    private val IntPattern = """^-?\d+$""".r 

    def fromString(
        row: Int,
        raw: String,
        min: Int,
        max: Int,
        fieldName: String = "points"
    ): Either[LogError.InvalidQuantity, Points] =
        val trimmed = raw.trim
        if !IntPattern.matches(trimmed) then
            Left(LogError.InvalidQuantity(row, fieldName, raw, "Value is not a valid integer format"))
        else
            trimmed.toIntOption match
                case None =>
                    Left(LogError.InvalidQuantity(row, fieldName, raw, "Error parsing integer value"))
                case Some(pts) if pts <= 0 =>
                    Left(LogError.InvalidQuantity(row, fieldName, raw, s"Value must be positive, but got: $pts"))
                case Some(pts) if pts < min || pts > max =>
                    Left(LogError.InvalidQuantity(row, fieldName, raw, s"Value must be between $min and $max, but got: $pts "))
                case Some(validPts) =>
                    Right(new Points(validPts))

    def unsafe(value: Int): Points = new Points(value)


enum LoyaltyEvent:
    case PointsEarned(receipt: ReceiptAmount)
    case PointsRedeemed(points: Points, drinksCount: Int = 1)
    case BirthdayBonus(points: Points)
    case InactivityPenalty(points: Points)


enum LogError:
    case MalformedRow(row: Int, raw: String, reason: String)
    case UnknownEvent(row: Int, eventCode: String)
    case InvalidAmount(row: Int, raw: String, reason: String)
    case InvalidQuantity(row: Int, field: String, raw: String, reason: String)
    case InsufficientPoints(available: Int, requested: Int)
    
    def errorType: String = this match
        case _: MalformedRow => "MalformedRow"
        case _: UnknownEvent => "UnknownEvent"
        case _: InvalidAmount => "InvalidAmount"
        case _: InvalidQuantity => "InvalidQuantity"
        case _: InsufficientPoints => "InsufficientPoints"

    def formatMessage: String = this match
        case MalformedRow(row, raw, reason) =>
            s"[Row $row | MalformedRow] $reason. Data: '$raw'"
        case UnknownEvent(row, code) =>
            s"[Row $row | UnknownEvent] Unknown event code: '$code'"
        case InvalidAmount(row, raw, reason) =>
            s"[Row $row | InvalidAmount] Invalid amount '$raw': $reason"
        case InvalidQuantity(row, field, raw, reason) =>
            s"[Row $row | InvalidQuantity] Invalid quantity for field '$field' with value '$raw': $reason"
        case InsufficientPoints(available, requested) =>
            s"[Invariant Violation | InsufficientPoints] Tried to redeem $requested points, but only $available points are available."


case class LoyaltyState(
    balance: Int,
    freeDrinksCount: Int,
    topChecks: List[BigDecimal]
)


object LoyaltyState:
    val empty: LoyaltyState = LoyaltyState(
        balance = 0,
        freeDrinksCount = 0,
        topChecks = List.empty[BigDecimal]
    )