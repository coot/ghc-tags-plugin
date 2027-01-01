* when writing tests:
  - use QuickCheck
  - use Arbitrary instances rather than forAll* functions
  - one property at a time
  - name properties `prop_{propertyName}`
  - if generated data needs an invariant to satisfy write a fix function, which
    can be re-used in the shrinker.
