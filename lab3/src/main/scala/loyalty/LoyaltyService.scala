package loyalty

import loyalty.LoyaltyEvent.*
import loyalty.LogError.*


object LoyaltyService:
    val GrivnasPerPoint: Int = 10

    case class ProcessingReport(
        finalState: LoyaltyState,
        rejectedRedemptions: Int,
        domainErrors: List[LogError.InsufficientPoints]
    )

    def applyEvent(
        state: LoyaltyState,
        event: LoyaltyEvent
    ): Either[LogError.InsufficientPoints, LoyaltyState] =
        event match
            case PointsEarned(receipt) =>
                val earnedPoints = (receipt.value / GrivnasPerPoint).toInt
                val updatedTopChecks = 
                    if earnedPoints > 0 then
                        (receipt.value :: state.topChecks).sortBy(amount => -amount).take(3)
                    else
                        state.topChecks
                
                Right(
                    state.copy(
                        balance = state.balance + earnedPoints,
                        topChecks = updatedTopChecks
                    )
                )
            case PointsRedeemed(points, drinksCount) =>
                if points.value > state.balance then
                    Left(InsufficientPoints(available = state.balance, requested = points.value))
                else
                    Right(
                        state.copy(
                            balance = state.balance - points.value,
                            freeDrinksCount = state.freeDrinksCount + drinksCount
                        )
                    )
            
            case BirthdayBonus(points) =>
                Right(state.copy(balance = state.balance + points.value))
            
            case InactivityPenalty(points) =>
                val newBalance = math.max(0, state.balance - points.value)
                Right(state.copy(balance = newBalance))
            
    def processEvents(
        events: List[LoyaltyEvent],
        initialState: LoyaltyState = LoyaltyState.empty
    ): Either[LogError.InsufficientPoints, LoyaltyState] =
        events.foldLeft[Either[LogError.InsufficientPoints, LoyaltyState]](Right(initialState)) {
            (accEither, event) =>
                accEither.flatMap(currentState => applyEvent(currentState, event))
        }
    
    def processEventsWithAudit(
        events: List[LoyaltyEvent],
        initialState: LoyaltyState = LoyaltyState.empty
    ): ProcessingReport =
        val (finalState, rejectedCount, reversedErrors) =
            events.foldLeft((initialState, 0, List.empty[LogError.InsufficientPoints])) {
                case ((currentState, rejectedCount, errors), event) =>
                    applyEvent(currentState, event) match
                        case Right(newState) =>
                            (newState, rejectedCount, errors)
                        case Left(overdraftError) =>
                            (currentState, rejectedCount + 1, overdraftError :: errors)
            }
        
        ProcessingReport(
            finalState = finalState,
            rejectedRedemptions = rejectedCount,
            domainErrors = reversedErrors.reverse
        )
    
    def currentBalance(state: LoyaltyState): Int = state.balance

    def totalFreeDrinks(state: LoyaltyState): Int = state.freeDrinksCount

    def top3Checks(state: LoyaltyState): List[BigDecimal] = state.topChecks