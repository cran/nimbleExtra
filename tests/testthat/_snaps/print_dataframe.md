# print_dataframe(default) works

    draws_df [1,000 x 5] (S3: draws_df/draws/tbl_df/tbl/data.frame)
     $ mu        : num [1:1000] 0 0 -0.284 1.036 1.036 ...
     $ sigma     : num [1:1000] 1 1 1 0.693 0.693 ...
     $ .chain    : int [1:1000] 1 1 1 1 1 1 1 1 1 1 ...
     $ .iteration: int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
     $ .draw     : int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
    
    # A tibble: 2 x 10
      variable  mean median    sd   mad     q5   q95  rhat ess_bulk ess_tail
      <chr>    <dbl>  <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl>    <dbl>    <dbl>
    1 mu       0.552  0.554 0.264 0.237 0.0911  1.01  1.01     267.     209.
    2 sigma    0.918  0.885 0.231 0.203 0.634   1.32  1.01     180.     148.
    
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1  0.00  1.00
    2  0.00  1.00
    3 -0.28  1.00
    4  1.04  0.69
    5  1.04  0.69
    6  1.04  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    ...
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1 0.015  0.91
    2 0.566  0.85
    3 0.822  0.85
    4 0.822  1.09
    5 0.840  0.69
    6 0.840  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(nothing) works

    

# print_dataframe(empty) works

    ===> empty:

# print_dataframe(str) works

    ===> str:
    draws_df [1,000 x 5] (S3: draws_df/draws/tbl_df/tbl/data.frame)
     $ mu        : num [1:1000] 0 0 -0.284 1.036 1.036 ...
     $ sigma     : num [1:1000] 1 1 1 0.693 0.693 ...
     $ .chain    : int [1:1000] 1 1 1 1 1 1 1 1 1 1 ...
     $ .iteration: int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
     $ .draw     : int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
    

# print_dataframe(summary) works

    ===> summary:
    # A tibble: 2 x 10
      variable  mean median    sd   mad     q5   q95  rhat ess_bulk ess_tail
      <chr>    <dbl>  <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl>    <dbl>    <dbl>
    1 mu       0.552  0.554 0.264 0.237 0.0911  1.01  1.01     267.     209.
    2 sigma    0.918  0.885 0.231 0.203 0.634   1.32  1.01     180.     148.
    

# print_dataframe(df) works

    ===> df:
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1  0.00  1.00
    2  0.00  1.00
    3 -0.28  1.00
    4  1.04  0.69
    5  1.04  0.69
    6  1.04  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    ...
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1 0.015  0.91
    2 0.566  0.85
    3 0.822  0.85
    4 0.822  1.09
    5 0.840  0.69
    6 0.840  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(head) works

    ===> head:
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1  0.00  1.00
    2  0.00  1.00
    3 -0.28  1.00
    4  1.04  0.69
    5  1.04  0.69
    6  1.04  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(tail) works

    ===> tail:
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1 0.015  0.91
    2 0.566  0.85
    3 0.822  0.85
    4 0.822  1.09
    5 0.840  0.69
    6 0.840  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(head,tail) works

    ===> head, tail:
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1  0.00  1.00
    2  0.00  1.00
    3 -0.28  1.00
    4  1.04  0.69
    5  1.04  0.69
    6  1.04  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1 0.015  0.91
    2 0.566  0.85
    3 0.822  0.85
    4 0.822  1.09
    5 0.840  0.69
    6 0.840  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(str,head,tail) works

    ===> str, head, tail:
    draws_df [1,000 x 5] (S3: draws_df/draws/tbl_df/tbl/data.frame)
     $ mu        : num [1:1000] 0 0 -0.284 1.036 1.036 ...
     $ sigma     : num [1:1000] 1 1 1 0.693 0.693 ...
     $ .chain    : int [1:1000] 1 1 1 1 1 1 1 1 1 1 ...
     $ .iteration: int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
     $ .draw     : int [1:1000] 1 2 3 4 5 6 7 8 9 10 ...
    
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1  0.00  1.00
    2  0.00  1.00
    3 -0.28  1.00
    4  1.04  0.69
    5  1.04  0.69
    6  1.04  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    
    # A draws_df: 6 iterations, 1 chains, and 2 variables
         mu sigma
    1 0.015  0.91
    2 0.566  0.85
    3 0.822  0.85
    4 0.822  1.09
    5 0.840  0.69
    6 0.840  0.69
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
    

# print_dataframe(...) works

    ===> ... [1, 3.14159, NA, ]:

