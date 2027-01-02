# Changelog

### 0.1.4 (Unreleased)

- Add the MARA ranking method
- Add tests for MARA reference values, SAW consistency, custom normalization, and single directions
- Add the REGIME ranking method
- Add tests for REGIME cardinal weights, ties, directions, and invalid inputs
- Add the WINGS weighting method
- Add tests for WINGS weights, negative influences, scaling, independent criteria, and invalid inputs
- Add the ROC (Rank Order Centroid) weighting method
- Add tests for ROC reference weights, tied ranks, reordered ranks, and invalid inputs
- Add the RAFSI ranking method
- Add tests for RAFSI reference values, rank reversal, default bounds, and invalid inputs
- Add the PROMETHEE ranking method with the U, V, linear, quasi, and level preference functions
- Add tests for PROMETHEE I relations and PROMETHEE II complete ranking
- Organize ranking methods and weighting methods into separate `ranking` and `weighting` source and test folders
- Add the weighting methods SWARA, PIPRECIA-S, SMART, SIWEC, SBWM, RANCOM, OPA, RRW, and RSW
- Add tests for the new weighting methods
- Add the FUCOM weighting method
- Add tests for the FUCOM weighting method
- Add the LBWA weighting method
- Add tests for the LBWA weighting method
- Add the normalization methods of JMcDM 0.9.0 that were missing in `Normalization`. They can be given to the methods with the `normalization` argument. The default normalizations and the user interface are not changed
  - `ComplementVectorNormNormalization`
  - `LogarithmicNormalization`. It throws an `IllegalArgumentException` if the matrix has values that are not positive
  - `InverseMaxMinRangeNormalization`
  - `DivideByColumnMaxNormalization`
  - `ReverseDivideByColumnMaxNormalization`
  - `TargetRangeNormalization`. The ideal value is the maximum or the minimum of the criterion; target values are not supported
  - `GroupedDivideByMaxMinNormalization`
- Add tests for the new normalization methods. The expected values are generated with JMcDM
- Add the weighting methods MAXC, MPSI, LODECI, Angular, SPC, CRISUS, LOGSTA, WENSLO, Centroidous, IQRBOW, and ITARA
- Add the ranking methods MOORA (reference and ratio), VIKOR, RAWEC, and SYAI
- Add Borda for combining the ranks of the methods. Tied alternatives share a rank, as in Copeland
- Add the weighting methods GMD-CRITIC, CRITIC-M, SCIV-Weight, D-CRITIC, and CCSD
- Add the ranking methods RAPS, MCRAT, RAMS, RATMI, WEDBA, Grey relational analysis, WISP, EATWIOS, PROBID, sPROBID, MULTIMOORA, COBRA, TODIM, and ORESTE. TODIM differs from JMcDM 0.9.0 for the minimized criteria, whose order is reversed there
- Add `StandardizationNormalization` and `SatisficingNormalization`, which are used by WEDBA and EATWIOS
- The new methods are not available in the user interface yet
