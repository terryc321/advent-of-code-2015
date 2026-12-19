
# RSA Cryptography

2. How RSA works
RSA starts with two primes, then calculates:
$
n=pq
$

It also calculates:
$
\phi(n)=(p-1)(q-1)
$

Then it chooses a public exponent e and calculates a private exponent d, such that:
$
ed \equiv 1 \pmod{\phi(n)}
$

The public key consists principally of:
- n — the modulus
- e — the public exponent
The private key contains d (and typically the original primes as well).

Encryption and decryption use modular exponentiation:
$
c=m^e \bmod n
$

$
m=c^d \bmod n
$

That's the mathematical heart of RSA.


## questions 

what is phi ?

$
\phi(n)
$


# challenge 1 

factor a small RSA modulus

```
n = 3233
```

write an fsharp to find p and q 

```
open Open.Numeric.Primes
open System.Numerics

// to answer if something is prime we use a inref 
let isPrime (n: BigInteger) =
    let mutable value = n
    Number.IsPrime(&value)

// look at all numbers 
let factors (n : bigint) =
    let rec find (n : bigint) (divisor : bigint) =
        if n <= 1I then
            []
        elif n % divisor = 0I then
            divisor :: find (n / divisor) divisor
        elif divisor * divisor > n then
            [ n ]
        else
            find n (divisor + 1I)
    find n 2I

let challenge1 = factors ( bigint.Parse "3233")
;;
val factors: n: bigint -> bigint list
val challenge1: bigint list = [53; 61]

```

# Challenge 2 — Recover the RSA private exponent

Given:
n = 3233
e = 17

Find d, using the extended Euclidean algorithm to calculate a modular inverse.


For RSA, we need to find the modular multiplicative inverse of $e$ modulo $\phi(n)$.

Given:
$n=3233,\quad e=17$

First, factorise $n$:
$3233 = 61 \times 53$

Therefore:
$$\phi(n)=(61-1)(53-1)=60\times52=3120$$

We need to find $d$ such that:
$17d \equiv 1 \pmod{3120}$

This is where the Extended Euclidean Algorithm comes in.
1. The Euclidean algorithm
First, repeatedly divide, keeping the remainders:

$3120 = 17 \times 183 + 9 $

$17 = 9 \times 1 + 8$

$9 = 8 \times 1 + 1$

$8 = 1 \times 8 + 0$

The GCD is 1, so an inverse exists.


2. Extended Euclidean algorithm
Now work backwards, expressing 1 in terms of 3120 and 17.

Starting with:
$1 = 9 - 8$

Substitute $8 = 17 - 9\$
$1 = 9 - (17-9)$

$1 = 2(9)-17$

Substitute \(9 = 3120 - 183(17)\):
$1 = 2(3120-183(17))-17$

Rearrange:
$1 = 2(3120)-367(17)$

Therefore:
$-367(17) \equiv 1 \pmod{3120}$

So:
$d=-367 \pmod{3120}$

$\boxed{d=2753}$

# RSA 



```
https://en.wikipedia.org/wiki/RSA_numbers#RSA-100

RSA-100 = 1522605027922533360535618378132637429718068114961380688657908494580122963258952897654000350692006139
```
