In CLaSH 0.6 and earlier, synchronous signals in CLaSH are modelled as streams of values, one value for every cycle of the clock. Additionally, a signal is annotated with the clock domain to which it is synchronised:

```
data Clock = Clk Symbol Nat

data Signal (clk :: Clock) a = a :- Signal clk a
```

