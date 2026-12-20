import Seq
import Prelude hiding (drop, filter, length, map, take)

balanceados :: Seq Char -> Bool
balanceados s =
  let valores = map (\c -> if c == '(' then 1 else -1) s
      (prefs, total) = scan (+) 0 valores
      nuncaNegativo = reduce (&&) True (map (\v -> v >= 0) prefs)
   in nuncaNegativo && total == 0