import Seq
import Prelude hiding (drop, filter, length, map, take)

-- Inciso e
group :: (a -> a -> Ordering) -> Seq a -> Seq a
group cmp s =
  let long = length s
      nSeq =
        tabulate
          ( \i ->
              if i == long - 1
                then (nth s i, True)
                else
                  if cmp (nth s i) (nth s (i + 1)) == EQ
                    then (nth s i, False)
                    else (nth s i, True)
          )
          long
      fSeq = filter (\(_, b) -> b) nSeq
   in map fst fSeq