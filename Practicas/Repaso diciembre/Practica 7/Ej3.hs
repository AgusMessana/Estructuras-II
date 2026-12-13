import Seq
import Prelude hiding (drop, filter, length, map, take)

aguaHist :: Seq Int -> Int
aguaHist s =
  let (sMaxL, _) = scan max 0 s
      (sMaxRInv, _) = scan max 0 (rev s)
      sMaxR = rev sMaxRInv
      agua = tabulate (\i -> max 0 (min (nth sMaxL i) (nth sMaxR i) - nth s i)) (length s)
   in reduce (+) 0 agua

rev :: Seq a -> Seq a
rev s =
  let l = length s
   in tabulate (\i -> (nth s (l - 1 - i))) l