# The situation in CLaSH 0.6 (and earlier)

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

Lastly, for the purpose of synthesis, we use [TopEntity](https://github.com/clash-lang/clash-prelude/blob/6c13578decb13c120f2df71306155bc71162b974/src/CLaSH/Annotations/TopEntity.hs#L190) annotation pragmas, specifically, the [ClockSource](https://github.com/clash-lang/clash-prelude/blob/6c13578decb13c120f2df71306155bc71162b974/src/CLaSH/Annotations/TopEntity.hs#L221), to tell the CLaSH compiler, whether, and if so, what component it should use to generate a clock signal. Additionally, if we use a [ClockSource](https://github.com/clash-lang/clash-prelude/blob/6c13578decb13c120f2df71306155bc71162b974/src/CLaSH/Annotations/TopEntity.hs#L221), we expect this clock-source to have a port indicating whether generated clock is stable, and attach the reset-signal corresponding to clock to this _lock/stable_ output-port.

## Improving the CLaSH 0.6 clock/reset situation
The CLaSH 0.6 situation with regards to clocks and resets has grown somewhat organically, without too much planning. This has led to some deficiencies, and "missing" features, which are given below in random order:
* Clock signals and reset pins cannot be mapped to specifically named pins using [TopEntity](https://github.com/clash-lang/clash-prelude/blob/6c13578decb13c120f2df71306155bc71162b974/src/CLaSH/Annotations/TopEntity.hs#L190) annotations (See https://github.com/clash-lang/clash-compiler/issues/145).
  * Related: reset signals cannot be separately connected from clock signals. 
* There is no support for gated clocks.
* PLLs, and other clock sources, cannot be specified as normal primitives, which lead to the need to update the [TopEntity](https://github.com/clash-lang/clash-prelude/blob/6c13578decb13c120f2df71306155bc71162b974/src/CLaSH/Annotations/TopEntity.hs#L190) to support things like PLLs with differential inputs: https://github.com/clash-lang/clash-prelude/commit/4ba0d55912429ac2f95367c8710dad082985f4ff#diff-bd030b0acb573174890730e856b38bb4
* There is no way to specify the reset behaviour of the memory primitives (active-high vs active-low, synchronous vs asynchronous, etc.)
  * Related: Memory elements cannot be reset within CLaSH using their reset ports, i.e., in order to have a memory component with a synchronous reset, a user would have to write something like:
    
    ```haskell
    regReset :: SClock clk -> a -> Signal clk Bool -> Signal clk a -> Signal clk a
    regReset clk i r d = register clk i (mux r (pure i) d)
    ```

    Thus creating extra logic in terms of `mux`, instead of being able to use the reset logic already available in the `register` primitive.
*  