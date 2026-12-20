import Seq
import Prelude hiding (drop, filter, length, map, take)

mcss :: Seq Int -> Int
mcss s =
  let (prefs, tot) = scan (+) 0 s
      sumas = append prefs (singleton tot)
      (prefs1, tot1) = scan min maxBound sumas
      mins = append (drop prefs1 1) (singleton tot1)
      n = length s
   in reduce max 0 (tabulate (\i -> nth sumas i - nth mins i) n + 1)