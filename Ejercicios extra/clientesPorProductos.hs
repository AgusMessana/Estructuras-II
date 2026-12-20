import Seq
import Prelude hiding (drop, filter, length, map, take)

-- Inciso a
clientesPorProducto :: Seq (String, String, Int) -> Seq (String, Int)
clientesPorProducto s =
  let noMonto = map (\(c, p, _) -> (p, c)) s
      prodCompr = collect noMonto
      dummyMap = map (\(p, sc) -> (p, map (\n -> (n, "")) sc)) prodCompr
      noRepNames = map (\(p, sn) -> (p, collect sn)) dummyMap
   in map (\(p, sDifN) -> (p, length sDifN)) noRepNames

-- Inciso b
base :: Int -> Int -> (Int, Int)
base u v = if v > u then (1, 1) else (0, 1)

combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
combine (s1, t1) (s2, t2) = (s, t)
  where
    t = t1 + t2
    s = if s2 == t2 then s1 + s2 else s2

mayorRacha :: Int -> Seq Int -> Int
mayorRacha u s =
  let baseS = map (base u) s
      (prefs, tot) = scan combine (0, 0) baseS
      finalS = append (drop prefs 1) (singleton tot)
      sufs = map fst finalS
   in reduce max minBound sufs