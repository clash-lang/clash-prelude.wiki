# CLaSH 0.6 and earlier

In CLaSH 0.6 and earlier, synchronous signals in CLaSH are modelled as streams of values, one value for every cycle of the clock. Additionally, a signal is annotated with the clock domain to which it is synchronised:

```haskell
data Clock = Clk Symbol Nat

data Signal (clk :: Clock) a = a :- Signal clk a
```

The most basic memory primitive is `register`, which gets a _singleton_ clock, and a reset value:

```haskell
data SSymbol :: Symbol -> * where ...
data SNat :: Nat -> * where ...
data SClock (clk :: Clock) where
   SClock :: SSymbol name -> SNat rate -> SClock ('Clk name rate)

register :: SClock clk -> a -> Signal clk a -> Signal clk a
register _ i s = i :- s
```

As you can see, the _singleton_ clock, `SClock clk`, is only used to annotate the register with its clock domain `clk`, and nothing else.
Also note that the specification does not indicate what reset behaviour the synthesized register should have: _synchronous_ or _asynchronous_ reset, or whether it is _active-high_, or _active-low/negated_.
At the moment, the CLaSH compiler opts to implement registers with _active-low/negated_, _asynchronous_ resets.

So how does clock routing work if the `register` primitive does not use its _singleton_ clock argument? Well, the CLaSH compiler __implicitly__ routes _clock_ and _reset_ signal based on whether:
* A primitive definition indicates it needed a clock or reset signal, using the special `~CLK[...]` and `~RES[...]` holes.
* And underlying component needs clocks and or resets.
 

