functionSig
    :: Int -- ^ first argument
    -> Int
    {- ^ second argument
    with multiline doc
    -}
    -> String -- ^ result
functionSigWithForall
    :: forall a
     . Int -- ^ first argument
    -> a
    {- ^ second argument
    with multiline doc
    -}
    -> String -- ^ result
functionSigWithContext
    :: (HasCallStack)
    => Int -- ^ first argument
    -> Int
    {- ^ second argument
    with multiline doc
    -}
    -> String -- ^ result
functionSigWithForallAndContext
    :: forall a
     . (HasCallStack)
    => Int -- ^ first argument
    -> a
    {- ^ second argument
    with multiline doc
    -}
    -> String -- ^ result

data DerivingWithDoc = DerivingWithDoc
    deriving
        ( Show -- ^ derived class
        )

newtype DerivingViaWithDoc = DerivingViaWithDoc Int
    deriving
        ( Show -- ^ derived class
        )
        via Int

haddockBeforeArrow
    :: Int -- ^ first argument
    -> (Int -> Int) -- ^ second argument
    -> String -- ^ result
haddockOnNextLine
    :: Int
    -- ^ first argument
    -> Int -- ^ second argument
    -> String
    -- ^ result
undocumentedArgument
    :: Int -- ^ first argument
    -> Int
    -> String -- ^ result

data ConstructorFields
    = ConstructorFields
        Int -- ^ first field
        String
        -- ^ second field
