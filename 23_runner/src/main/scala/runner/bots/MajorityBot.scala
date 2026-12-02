package runner.bots

import runner.*

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:
    def this(seed: Long = 2026L) = this(List(
        new StrategicBot(seed + 303L),
        new ReflexBot(seed + 202L),
        new GreedyBot(seed + 101L)
    ))

    private val fastReflex = new ReflexBot(0L)

    private val FastPathBudgetNanos: Long = 220_000L
    override def name: String = "MajorityEnsembleBot"
    
    override def decide(observation: Observation): Action =
        if observation.timeBudgetNanos < FastPathBudgetNanos then
            fastReflex.decide(observation)
        else
            observation.upcoming.headOption match
                case None => Action.KeepRunning

                case Some(nextSlice) =>
                    val currentLane = observation.hero.lane

                    val safeVotes: List[Action] = bots
                        .map(_.decide(observation))
                        .filter(action => BotPhysics.isActionSafe(nextSlice, currentLane, action))
                    
                    safeVotes match
                        case Nil => fastReflex.decide(observation)
                        case a :: Nil => a
                        case a :: _ :: Nil => a
                        case a :: b :: c :: Nil =>
                            if b == c then b else a
                        case _ =>
                            val bestOption = safeVotes
                                .groupBy(identity)
                                .view
                                .mapValues(_.size)
                                .maxByOption(_._2)
                        
                            bestOption match
                                case Some((winnerAction, maxVotes)) if maxVotes >= 2 => winnerAction

                                case _ => safeVotes.headOption.getOrElse(fastReflex.decide(observation))
                        
