In CLaSH 0.6 and earlier, synchronous signals in CLaSH are modelled as streams of values, one value for every cycle of the clock. Additionally, a signal is annotated with the clock domain to which it is synchronised:

```haskell
data Clock = Clk Symbol Nat

data Signal (clk :: Clock) a = a :- Signal clk a
```

The most basic memory primitive is `register`, which get a _singleton_ clock, and a reset value:

```haskell
data SSymbol :: Symbol -> * where ...
data SNat :: Nat -> * where ...
data SClock (clk :: Clock) where
   SClock :: SSymbol name -> SNat rate -> SClock ('Clk name rate)

register :: SClock clk -> a -> Signal clk a -> Signal clk a
register _ i s = i :- s
```
 

