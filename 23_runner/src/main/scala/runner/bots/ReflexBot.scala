package runner.bots

import runner.*

class ReflexBot(seed: Long = 202L) extends CyberBot:
    override def name: String = "ReflexBot"

    override def decide(observation: Observation): Action =
        observation.upcoming.headOption match
            case None => Action.KeepRunning

            case Some(nextSlice) =>
                val lane = observation.hero.lane

                val has0 = nextSlice.hasObstacleAt(lane, Height.Low)
                val has1 = nextSlice.hasObstacleAt(lane, Height.Mid)
                val has2 = nextSlice.hasObstacleAt(lane, Height.High)

                (has0, has1, has2) match
                    case (false, false, false) => 
                        if nextSlice.coinAt(lane, Height.High).isDefined &&
                            nextSlice.coinAt(lane, Height.Low).isEmpty &&
                            nextSlice.coinAt(lane, Height.Mid).isEmpty
                        then Action.Jump
                        else Action.KeepRunning
                    case (false, false, _) => Action.KeepRunning
                    case (false, true, _) => Action.Duck
                    case (true, _, false) => Action.Jump
                    case (true, _, true) => chooseSafeLane(nextSlice, lane)
    
    private def chooseSafeLane(slice: TunnelSlice, currentLane: Lane): Action =
        currentLane match
            case Lane.Left => Action.MoveRight

            case Lane.Right => Action.MoveLeft

            case Lane.Center =>
                if BotPhysics.isSafe(slice, Lane.Left, Stance.Running) then Action.MoveLeft
                else if BotPhysics.isSafe(slice, Lane.Right, Stance.Running) then Action.MoveRight
                else Action.MoveLeft