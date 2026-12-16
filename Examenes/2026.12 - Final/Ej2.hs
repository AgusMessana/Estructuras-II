import Seq
import Prelude hiding (drop, filter, length, map, take)

type Result = Seq (String, String, String, Int, Int)

-- Inciso a
equipoGoleador :: Result -> String
equipoGoleador s =
  let lGoals = map (\(_, el, _, gl, _) -> (el, gl)) s
      vGoals = map (\(_, _, ev, _, gv) -> (ev, gv)) s
      teamsGoals = append lGoals vGoals
      goalsPTeam = collect teamsGoals
      tGoalsPTeam = map (\(t, goals) -> (t, reduce (+) 0 goals)) goalsPTeam
   in fst (reduce maxPair ("", 0) tGoalsPTeam)

maxPair :: (a, Int) -> (a, Int) -> (a, Int)
maxPair (t1, g1) (t2, g2) = if g1 >= g2 then (t1, g1) else (t2, g2)

-- Inciso b
goles :: Result -> String -> Seq Int
goles s team =
  let teamMatches = filter (\(_, el, ev, _, _) -> team == el || team == ev) s
      teamGoals = map (\(_, el, ev, gl, gv) -> if team == el then (gl, gv) else (gv, gl)) teamMatches
      teamPoints = map (\(gf, gc) -> if gf > gc then 3 else if gf == gc then 1 else 0) teamGoals
      (acum, tot) = scan (+) 0 teamPoints
   in append (drop acum 1) (singleton tot)