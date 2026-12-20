import Seq
import Prelude hiding (drop, filter, length, map, take)

goleadores :: Int -> Seq (String, String, Int) -> Seq String
goleadores k s =
  let goles = map (\(j, _, g) -> (j, g)) s
      golPJug = collect goles
      golTot = map (\(j, sg) -> (j, reduce (+) 0 sg)) golPJug
      cumplen = filter (\(j, gt) -> gt >= k) golTot
   in map fst cumplen