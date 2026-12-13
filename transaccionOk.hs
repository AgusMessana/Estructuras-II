import Seq
import Prelude hiding (drop, filter, length, map, take)

type Pesos = Float

type Dolares = Float

type Cotizacion = Float

data Transaccion = Depositar Pesos | Comprar Int Cotizacion | Vender Int Cotizacion

eval :: Transaccion -> (Pesos, Dolares)
eval (Depositar pesos) = (pesos, 0)
eval (Comprar n cot) = let x = fromIntegral n in (-x * cot, x)
eval (Vender n cot) = let x = fromIntegral n in (x * cot, -x)

transOk = [Depositar 100000, Comprar 100 1000, Vender 20 500, Comprar 5 1000]

transFail1 = [Depositar 100000, Vender 20 500, Comprar 100 1000, Comprar 5 1000]

transFail2 = [Depositar 100, Comprar 100 1000]

transaccionOk :: Seq Transaccion -> Bool
transaccionOk s =
  let mappedS = map eval s
      (prefixes, tot) = scan sumPair (0, 0) mappedS
      balanceS = append prefixes (singleton tot)
      filteredBalanceS = filter (\(p, d) -> p < 0 || d < 0) balanceS
      lengthFiltered = length filteredBalanceS
   in lengthFiltered == 0

sumPair :: (Float, Float) -> (Float, Float) -> (Float, Float)
sumPair (p1, d1) (p2, d2) = (p1 + p2, d1 + d2)