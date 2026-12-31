# Unites work

    Code
      unites(dat, sets = list(xy = c("x", "y"), xz = c("x", "z")))
    Output
      # A tibble: 3 x 5
        xy    xz    x     y     z    
        <chr> <chr> <chr> <chr> <chr>
      1 a_d   a_g   a     d     g    
      2 b_e   b_h   b     e     h    
      3 c_f   c_i   c     f     i    

---

    Code
      unites(dat, sets = list(xy = c("x", "y"), xz = c("x", "z")), remove = TRUE)
    Output
      # A tibble: 3 x 2
        xy    xz   
        <chr> <chr>
      1 a_d   a_g  
      2 b_e   b_h  
      3 c_f   c_i  

