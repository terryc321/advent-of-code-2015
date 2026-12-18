
# RSA Cryptography

2. How RSA works
RSA starts with two primes, then calculates:
\[
n=pq
\]

It also calculates:
\[
\phi(n)=(p-1)(q-1)
\]

Then it chooses a public exponent e and calculates a private exponent d, such that:
\[
ed \equiv 1 \pmod{\phi(n)}
\]

The public key consists principally of:
- n — the modulus
- e — the public exponent
The private key contains d (and typically the original primes as well).

Encryption and decryption use modular exponentiation:
\[
c=m^e \bmod n
\]

\[
m=c^d \bmod n
\]

That's the mathematical heart of RSA.


## questions 

what is phi ?

\[
\phi(n)
\]


