import Seq
import Prelude hiding (drop, filter, length, map, take)

picoMasAlto :: Seq Int -> Maybe (Int, Int)
picoMasAlto s =
  let n = length s
      pPicos =
        tabulate
          ( \i ->
              if i == 0 || i == n - 1
                then (i, 0)
                else
                  if nth s i > nth s (i - 1) && nth s i > nth s (i + 1) then (i, nth s i - max (nth s (i - 1)) (nth s (i + 1))) else (i, 0)
          )
          n
      picos = filter (\(_, p) -> p > 0) pPicos
      pico = reduce (\(i1, p1) (i2, p2) -> if p1 >= p2 then (i1, p1) else (i2, p2)) (0, 0) picos
   in if snd pico == 0 then Nothing else Just pico

-- Versión sin lambdas
picoMasAlto' :: Seq Int -> Maybe (Int, Int)
picoMasAlto' s =
  let pPicos = tabulate prominencia n
      picos = filter (\(_, p) -> p > 0) pPicos
      pico = reduce mejor (0, 0) picos
   in if snd pico == 0 then Nothing else Just pico
  where
    n = length s

    prominencia i
      | i == 0 || i == n - 1 = (i, 0)
      | esPico = (i, actual - max izq der)
      | otherwise = (i, 0)
      where
        actual = nth s i
        izq = nth s (i - 1)
        der = nth s (i + 1)
        esPico = actual > izq && actual > der

    mejor (i1, p1) (i2, p2)
      | p1 >= p2 = (i1, p1)
      | otherwise = (i2, p2)