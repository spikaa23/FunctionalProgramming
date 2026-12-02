package runner.bots

import runner.*

private final case class LaneScores(
    left: Option[Int],
    center: Option[Int],
    right: Option[Int]
):
    def forLane(lane: Lane): Option[Int] = lane match
        case Lane.Left => left
        case Lane.Center => center
        case Lane.Right => right

class StrategicBot(seed: Long = 303L) extends CyberBot:
    override def name: String = "StrategicBot"

    private val BaseScores: LaneScores = LaneScores(Some(0), Some(0), Some(0))

    override def decide(observation: Observation): Action =
        val maxDepth = adaptiveDepth(observation.timeBudgetNanos)
        val horizon = observation.upcoming.take(maxDepth)

        horizon match
            case Nil => Action.KeepRunning

            case firstSlice :: futureSlices =>
                val futureReachability: LaneScores =
                    futureSlices.foldRight(BaseScores) { (slice, nextScores) => 
                        LaneScores(
                            left = bestScoreForLane(slice, Lane.Left, nextScores),
                            center = bestScoreForLane(slice, Lane.Center, nextScores),
                            right = bestScoreForLane(slice, Lane.Right, nextScores)
                        )
                    }

                val currentLane = observation.hero.lane

                val bestStrategicAction: Option[Action] =
                    BotPhysics
                        .legalActions(currentLane)
                        .flatMap { action => 
                            evaluateAction(firstSlice, currentLane, action, futureReachability)
                            .map(score => (action, score))
                        }
                        .maxByOption(_._2)
                        .map(_._1)
                 
                bestStrategicAction.getOrElse {
                    BotPhysics
                        .legalActions(currentLane)
                        .find(action => BotPhysics.isActionSafe(firstSlice, currentLane, action))
                        .getOrElse(Action.KeepRunning)
                }

    private def bestScoreForLane(
        slice: TunnelSlice,
        lane: Lane,
        nextScores: LaneScores
    ): Option[Int] =
        BotPhysics
            .legalActions(lane)
            .flatMap(action => evaluateAction(slice, lane, action, nextScores))
            .maxOption


    private def evaluateAction(
        slice: TunnelSlice,
        lane: Lane,
        action: Action,
        nextScores: LaneScores
    ): Option[Int] =
        val (nextLane, nextStance) = BotPhysics.nextPosition(lane, action)
        if !BotPhysics.isSafe(slice, nextLane, nextStance) then None
        else
            nextScores.forLane(nextLane).map { futureScore => 
                val coins = BotPhysics.coinGain(slice, nextLane, nextStance)
                val centerBonus = if nextLane == Lane.Center then 1 else 0
                coins * 100 + centerBonus + futureScore
            }
    
    private def adaptiveDepth(budgetNanos: Long): Int = 
        if budgetNanos >= 600_000L then 8
        else if budgetNanos >= 300_000L then 4
        else if budgetNanos >= 150_000L then 2
        else 1
