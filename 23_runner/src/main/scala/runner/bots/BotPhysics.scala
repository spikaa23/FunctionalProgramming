package runner.bots

import runner.*

object BotPhysics:
    private val LeftActions: List[Action] = 
        List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveRight)
    private val RightActions: List[Action] =
        List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft)
    private val CenterActions: List[Action] =
        List(Action.KeepRunning, Action.Jump, Action.Duck, Action.MoveLeft, Action.MoveRight)


    def legalActions(currentLane: Lane): List[Action] = currentLane match
        case Lane.Left => LeftActions
        case Lane.Right => RightActions
        case Lane.Center => CenterActions

    def nextPosition(currentLane: Lane, action: Action): (Lane, Stance) = action match
        case Action.MoveLeft => (currentLane.left.getOrElse(currentLane), Stance.Running)
        case Action.MoveRight => (currentLane.right.getOrElse(currentLane), Stance.Running)
        case Action.Jump => (currentLane, Stance.Jumping)
        case Action.Duck => (currentLane, Stance.Ducking)
        case Action.KeepRunning => (currentLane, Stance.Running)

    def isSafe(slice: TunnelSlice, lane: Lane, stance: Stance): Boolean = stance match
        case Stance.Running => !slice.hasObstacleAt(lane, Height.Low) && !slice.hasObstacleAt(lane, Height.Mid)
        case Stance.Jumping => !slice.hasObstacleAt(lane, Height.High)
        case Stance.Ducking => !slice.hasObstacleAt(lane, Height.Low)

    def isActionSafe(slice: TunnelSlice, currentLane: Lane, action: Action): Boolean =
        val (nextLane, nextStance) = nextPosition(currentLane, action)
        isSafe(slice, nextLane, nextStance)

    def coinGain(slice: TunnelSlice, lane: Lane, stance: Stance): Int = stance match
        case Stance.Running => slice.coinAt(lane, Height.Low).getOrElse(0) + slice.coinAt(lane, Height.Mid).getOrElse(0)
        case Stance.Jumping => slice.coinAt(lane, Height.High).getOrElse(0)
        case Stance.Ducking => slice.coinAt(lane, Height.Low).getOrElse(0)