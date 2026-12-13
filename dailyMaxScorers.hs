import Seq
import Prelude hiding (drop, filter, length, map, take)

dailyMaxScorers :: Int -> Int -> Seq (String, Seq Int) -> Seq (Int, Int, Seq (String))
dailyMaxScorers d n s =
  let s1 = map (\(pid, gs) -> (pid, accum gs)) s
      accum gs =
        let (a, t) = scan (+) 0 gs
         in append (drop a 1) (singleton t)
      s2 = tabulate (\i -> (i + 1, tabulate (\j -> (fst (nth s1 j), nth (snd (nth s1 j)) i)) n)) d
      s3 = map computeDayMaxGoals s2
   in map filterDayMaxScorers s3

computeDayMaxGoals :: (Int, Seq (String, Int)) -> (Int, Int, Seq (String, Int))
computeDayMaxGoals (d, s) =
  let goalsDay = map snd s
      maxGoalsDay = reduce max 0 goalsDay
   in (d, maxGoalsDay, s)

filterDayMaxScorers :: (Int, Int, Seq (String, Int)) -> (Int, Int, Seq String)
filterDayMaxScorers (d, g, s) =
  let maxScorers = filter (\(pid, gs) -> gs == g) s
      names = map fst maxScorers
   in (d, g, names)