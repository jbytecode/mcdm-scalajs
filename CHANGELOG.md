# Changelog

### 0.1.4 (Unreleased)

- Add the normalization methods of JMcDM 0.9.0 that were missing in `Normalization`. They can be given to the methods with the `normalization` argument. The default normalizations and the user interface are not changed
  - `ComplementVectorNormNormalization`
  - `LogarithmicNormalization`. It throws an `IllegalArgumentException` if the matrix has values that are not positive
  - `InverseMaxMinRangeNormalization`
  - `DivideByColumnMaxNormalization`
  - `ReverseDivideByColumnMaxNormalization`
  - `TargetRangeNormalization`. The ideal value is the maximum or the minimum of the criterion; target values are not supported
  - `GroupedDivideByMaxMinNormalization`
- Add tests for the new normalization methods. The expected values are generated with JMcDM
