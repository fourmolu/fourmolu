
class Shape a where
    area :: a -> Double
    perimeter :: a -> Double
    perimeter _ = 0


    name :: a -> String


instance Shape Double where
    area r = pi * r * r
    perimeter r = 2 * pi * r


    name _ = "circle"


newtype Square = Square Double
newtype Circle = Circle Double
