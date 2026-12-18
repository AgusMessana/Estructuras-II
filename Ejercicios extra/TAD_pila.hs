{-
tad Pila (A : Set) where
  import Bool, Nat
  vacia   : Pila A
  push    : A → Pila A → Pila A
  pop     : Pila A → Pila A
  top     : Pila A → A
  esVacia : Pila A → Bool
  tamaño  : Pila A → Nat
-}

-- Inciso a
{-
Constructores: vacia / push

pop vacia = vacia
pop (push x c) = c
top (push x c) = x
esVacia vacia = True
esVacia (push x c) = False
tamaño vacia = 0
tamaño (push x c) = 1 + tamaño c
-}

-- Inciso b
{-
Constructores: vacia / push
Modelo a utilizar: secuencias

vacia = ⟨⟩
push x ⟨x_1, x_2, ..., x_n⟩ = ⟨x, x_1, x_2, ..., x_n⟩
pop ⟨⟩ = ⟨⟩
pop ⟨x_1, x_2, ..., x_n⟩ = ⟨x_2, x_3, ..., x_n⟩, si n > 0
top ⟨x_1, x_2, ..., x_n⟩ = x_1, si n > 0
esVacia ⟨⟩ = True
esVacia ⟨x_1, x_2, ..., x_n⟩ = False, si n > 0
tamaño ⟨x_1, x_2, ..., x_n⟩ = n
-}

-- Inciso c
class Pila p where
  vacia :: p a
  push :: a -> p a -> p a
  pop :: p a -> p a
  top :: p a -> a
  esVacia :: p a -> Bool
  tamaño :: p a -> Int

instance Pila [] where
  vacia = [] -- O(1)
  push x xs = x : xs -- O(1)
  pop [] = [] -- O(1)
  pop (x : xs) = xs -- O(1)
  top = head -- O(1)
  esVacia = null -- O(1)
  tamaño = length -- O(n), con n la cantidad de elementos de la lista

-- Inciso d
newtype PilaN a = P (Int, [a])   -- (tamaño, elementos)

instance Pila PilaN where
  vacia                = P (0, [])              -- O(1)
  push x (P (n, xs))  = P (n + 1, x : xs)      -- O(1)
  pop (P (_, []))     = P (0, [])              -- O(1)
  pop (P (n, _ : xs)) = P (n - 1, xs)
  top (P (_, x : _))  = x                       -- O(1)
  esVacia (P (_, xs)) = null xs                 -- O(1)
  tamaño (P (n, _))   = n                       -- O(1)