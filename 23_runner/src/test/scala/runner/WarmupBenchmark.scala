package runner

import runner.bots.MajorityBot

object WarmupBenchmark:
    def main(args: Array[String]): Unit =
        val seeds = List(1001L, 2026L, 4242L, 7777L, 9999L)

        println("🔥 JVM Warmup (5 seeds)...")
        for i <- 1 to 5 do
            new Engine(new MajorityBot(i), GameMode.Benchmark, i, maxTicks = 500, stopBudgetUs = Some(50L)).run()
        
        println("\n📊 BENCHMARK (5 seeds) (--stop-us=50)")
        val benchResults = seeds.map { s =>
            val res = new Engine(new MajorityBot(s), GameMode.Benchmark, s, maxTicks = 2000, stopBudgetUs = Some(50L)).run()
            println(f"  Seed $s%4d | Dist: ${res.distance}%3d m | Coins: ${res.coinsCollected}%3d | Score: ${res.score}%4d | Timeouts: ${res.timeoutsCount}%2d | ${res.deathReason.getOrElse("OK")}")
            res
        }

        val medScore = benchResults.map(_.score).sorted.apply(2)
        val medDist = benchResults.map(_.distance).sorted.apply(2)
        val medTimeouts = benchResults.map(_.timeoutsCount).sorted.apply(2)
        println(f"\n🏆 BENCHMARK MEDIAN: Score = $medScore | Distance = $medDist m | Timeouts = $medTimeouts")