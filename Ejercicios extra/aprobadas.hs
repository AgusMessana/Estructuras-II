import Seq
import Prelude hiding (drop, filter, length, map, take)

type Notas = Seq (String, String, Int) -- (alumno, materia, nota)

aprobadas :: Notas -> Seq (String, Int)
aprobadas s =
  let cursadas = map (\(name, _, nota) -> (name, nota)) s
      nameYNotas = collect cursadas
      aprob = map (\(name, notas) -> (name, map (\n -> if n >= 6 then 1 else 0) notas)) nameYNotas
   in map (\(name, notas) -> (name, reduce (+) 0 notas)) aprob