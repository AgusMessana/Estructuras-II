import Seq
import Prelude hiding (drop, filter, length, map, take)

saldos :: Seq Int -> Seq Int
saldos s =
  let (acum, tot) = scan (+) 0 s
   in append (drop acum 1) (singleton tot)

primerRojo :: Seq Int -> Int
primerRojo s =
  let n = length s
      movs = saldos s
      movsInd = tabulate (\i -> (nth movs i, i)) n
      negSald = filter (\(mov, _) -> mov < 0) movsInd
   in if length negSald == 0 then -1 else snd (nth negSald 0)