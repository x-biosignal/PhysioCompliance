# Extract the compliance audit trail

Extract the compliance audit trail

## Usage

``` r
auditTrail(x)
```

## Arguments

- x:

  A
  [PhysioExperiment::PhysioExperiment](https://rdrr.io/pkg/PhysioExperiment/man/PhysioExperiment.html)
  object.

## Value

An `audit_trail` data frame with a `details` list-column. An
uninitialized object returns a zero-row trail.

## Examples

``` r
x <- PhysioExperiment::PhysioExperiment(
  assays = list(raw = matrix(1:6, nrow = 3)),
  samplingRate = 100
)
x <- initializeAuditTrail(x, actor = "operator-01")
auditTrail(x)
#> <audit_trail> 1 event
#>  sequence                   timestamp       actor                 action
#>         1 2026-12-24T14:45:05.814847Z operator-01 initialize_audit_trail
#>                   reason
#>  audit trail initialized
#>                                                       record_hash
#>  0d454b712796f01a80a8bdacb3593df53ec121b70b4202737f1f6d2cc2c9d550
#>                                                     previous_hash
#>  0000000000000000000000000000000000000000000000000000000000000000
#>                                                        entry_hash
#>  0a3cfc516dc41d33e9b07d586cec873c74dfc4cda412cf0e28db1e4d8eca5f1b
#>  hash_algorithm serialization_version  details
#>          sha256                     3 <list:2>
```
