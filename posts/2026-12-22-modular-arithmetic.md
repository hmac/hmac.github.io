---
title: Notes on Modular Arithmetic
publish: true
---
# Notes on Modular Arithmetic

I did some work recently on arithmetic modulo large numbers, which as far as I know is mostly used in cryptography. Anyway, here are some things I learned.

## Big integers

A 64-bit register can represent unsigned integers up to $2^{64}-1$. For bigger numbers, we need more space. It seems a typical approach is, conceptually, to just use more 64-bit chunks to hold the higher digits
```
           chunk 2                     chunk 1
|128        ...            |64          ...          |0
00000000000[...]00000001234567894737416[...]3873461938
```

So we can store an arbitrarily large integer in an array of 64-bit words, where the first word holds the part of the number up to $2^{64}-1$, the second word holds the part of the number  between $2^{64}$ and $2^{128}-1$, and so on.

Another way of thinking of this is that the number is a polynomial in powers of $\beta = 2^{64}$, where each word holds a coefficient $c_i$.

$$
n = c_0 + c_1\beta + c_2\beta^2 + c_s\beta^3 + ...
$$

This also hints at the idea that we can do operations on these numbers in parts, coefficient-by-coefficient, as long as we handle the cases where the result overflows a particular coefficient.

Another view on the same representation is that we're just using larger integer types. Both conceptually and in physical structure, there's no difference between an array of two 64-bit words and a single 128-bit word.

## Modular arithmetic

Modular arithmetic is arithmetic modulo some number $N$, where any number over $N$ is "wrapped around" until we get a number $< N$. This is the same as dividing by $N$ and taking the remainder. In school I think they used to say it's like doing arithmetic on a clock, where after 12 you get to 1.

$$
a \mod N = a - \frac{a}{N}\cdot N
$$

(where $\frac{a}{N}$ is exact integer division, rounding to 0).

But division on a CPU is really expensive. For example on Skylake a 64-bit `DIV` instruction has a latency of 88 cycles[^1], compared to 3 cycles for a 64-bit `MUL` and 1 cycle for an `ADD`. So if we can find a way to replace division with multiplication and addition, we'll get a big speedup.

One way to speed up multiplication is to transform the arguments into a different form which admits a more efficient multiplication algorithm, *Montgomery form*. The Montgomery form of a number $A$ is $A' = R A \mod N$. $R$ is a constant that we must choose such that $\gcd(N,R) = 1$, i.e. $N$ and $R$ have no common divisors. This is also known as "$N$ is *coprime* to $R$".

In Montgomery form addition and subtraction are what we'd expect, because we've just scaled by a constant factor. But multiplication is different, we want to use

$$
\text{MontgomeryMul}(A', B') = \frac{A' B'}{R} \mod N
$$

The next trick is to choose a value for $R$ that makes the division efficient. Any power of 2 will mean we can divide using a bit shift, and so that's what we do. We set $R= 2^{64n}$ where $n$ is the number of 64-bit words required to represent the number $N$. Then we get the following algorithm for computing $\text{MontgomeryMul}(A', B')$ which is called REDC.

### REDC

First, precompute the number $\mu$ such that $\mu N = -1 \mod 2^{64}$. 
Then compute the normal multiplication $C = A' B'$. $C$ will take up to $2n$ 64-bit words ($n$ is the number of words used by $N$). $C$ will thus be represented by a series of coefficients $c_0, c_1, ..., c_{n-1}$.
Iterate over $i$ from $0$ to $n-1$, and on each iteration calculate:
- $q_i = \mu c_i \mod 2^{64}$
- $C = C + q_i N 2^{64i}$
Then let $R = \frac{C}{2^{64n}}$. Finally if $R \ge 2^{64n}$ then let $R = R - N$.
$R$ is now the result of the multiplication in Montgomery form.

In my case $N < 2^{32}$ which simplified things a bit: $n = 1$ and so there are only two coefficients $c_0$ and $c_1$ to worry about.

My implementation was

```rust
const fn redc(c: u64, n: u32, mu: u32) -> u32 {
    let c_lo = c as u32;
    let c_hi = (c >> 32) as u32;

    let q = mu.wrapping_mul(c_lo);
    let qn = q as u64 * n as u64; // this may be > 2^32
    let mut r = c_hi as u64 + (qn >> 32);
    if c_lo > 0 {
        r += 1;
    }
    (if r >= n as u64 { r - n as u64 } else { r }) as u32
}
```

This assumes we've already computed `c` as a normal multiplication of two `u32`s, extended to `u64` so there's no overflow. Then $c_0$ is the low half of `c` and $c_1$ is the high half. $\mu c_i \mod 2^{64}$ is conveniently just a normal multiplication in `u64` that wraps on overflow.

The next bit is subtle. First, notice that in computing $R$ we divide $C$ by $2^{64}$ (remember $n=1$). This is equivalent to taking just the high 32 bits from $C$, after adding $q_0N$. But we can just take the high 32 bits from $C$ _before_ this addition, as long as we apply any carry from adding the low bits of $q_0N$ to the low bits of $C$. Now for some reason I don't fully understand, the carry from this addition will be zero unless $c_0 > 0$, in which case it will be 1. So we can implement this by storing $c_1 + \frac{q_0N}{\beta}$ in $R$, and then adding 1 if $c_0 > 0$. Finally, the result may be off by $N$, so we perform one subtraction if that's the case.

Calculating $\mu$ is also a bit of a mystery to me. My code is this

```rust
const fn montgomery_mu(n: u32) -> u32 {
    let mut x = n;
    for _ in 0..5 {
        // x = x * (2 - n * x)
        let _1 = n.wrapping_mul(x);
        let _2 = 2u32.wrapping_sub(_1);
        x = x.wrapping_mul(_2);
    }
    x.wrapping_neg()
}
```

where we iteratively refine it, starting with $\mu_0 = N$ and then applying $\mu_{i+1} = \mu_i (2 - N\mu_i) \mod 2^{64}$, then finally $\mu = -\mu_5$.

I barely scratched the surface of this topic, it is huge and very mathy. Some references I found useful:

- [Modern Computer Arithmetic]([https://doi.org/10.1017/CBO9780511921698](https://doi.org/10.1017/CBO9780511921698))
- [Handbook of Applied Cryptography](https://cacr.uwaterloo.ca/hac/)

[^1]: [https://www.agner.org/optimize/instruction_tables.pdf](https://www.agner.org/optimize/instruction_tables.pdf)
