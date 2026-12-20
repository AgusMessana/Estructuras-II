import Seq
import Prelude hiding (drop, filter, length, map, take)

destinoFavorito :: Seq (String, String, Int) -> Seq (String, String)
destinoFavorito s =
  let namePlace = map (\(p, d, km) -> (p, d)) s
      placesPName = collect namePlace
      dummyMap = map (\(n, sd) -> (n, map (\d -> (d, 1)) sd)) placesPName
      countPlaces = map (\(n, spd) -> (n, collect spd)) dummyMap
      cantPlaces = map (\(n, spdc) -> (n, map (\(d, sc) -> (d, reduce (+) 0 sc)) spdc)) countPlaces
      maxVisit = map (\(n, sdc) -> (n, reduce maxPair ("", 0) sdc)) cantPlaces
   in map (\(n, pd) -> (n, fst pd)) maxVisit

maxPair :: (a, Int) -> (a, Int) -> (a, Int)
maxPair (s1, c1) (s2, c2) = if c1 >= c2 then (s1, c1) else (s2, c2)