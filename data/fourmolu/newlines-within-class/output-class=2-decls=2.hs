
class Shape a where
    area :: a -> Double


    perimeter :: a -> Double
    perimeter _ = 0


instance Shape Double where
    area r = pi * r * r


    perimeter r = 2 * pi * r


newtype Square = Square Double


newtype Circle = Circle Double
