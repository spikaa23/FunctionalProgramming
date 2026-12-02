package runner.bots

import runner.*

class GreedyBot(seed: Long = 101L) extends CyberBot:
    override def name: String = "GreedyBot"
    
    override def decide(observation: Observation): Action =
        observation.upcoming match
            case Nil => Action.KeepRunning

            case nextSlice :: tail =>
                val currentLane = observation.hero.lane

                val safeActions = BotPhysics
                    .legalActions(currentLane)
                    .filter(action => BotPhysics.isActionSafe(nextSlice, currentLane, action))

                val secondSliceOpt: Option[TunnelSlice] = tail.headOption

                safeActions.maxByOption(
                    action => scoreAction(action, currentLane, nextSlice, secondSliceOpt)
                ).getOrElse(Action.KeepRunning)

    private def scoreAction(
        action: Action,
        currentLane: Lane,
        nextSlice: TunnelSlice,
        secondSliceOpt: Option[TunnelSlice]
    ): Int =
        val (nextLane, nextStance) = BotPhysics.nextPosition(currentLane, action)
        val immediateCoins = BotPhysics.coinGain(nextSlice, nextLane, nextStance)

        val futureCoins = secondSliceOpt match
            case None => 0

            case Some(secondSlice) => 
                val safeSecondCoins = BotPhysics
                    .legalActions(nextLane)
                    .filter(a2 => BotPhysics.isActionSafe(secondSlice, nextLane, a2))
                    .map { a2 =>
                        val (l2, s2) = BotPhysics.nextPosition(nextLane, a2)
                        BotPhysics.coinGain(secondSlice, l2, s2)
                    }
                if safeSecondCoins.isEmpty then -10_000
                else safeSecondCoins.max

        val centerBonus = if nextLane == Lane.Center then 1 else 0
        immediateCoins * 100 + futureCoins * 50 + centerBonus    
