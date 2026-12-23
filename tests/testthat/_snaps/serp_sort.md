# serp_sort gives clear errors for invalid inputs

    Code
      serp_sort(d)
    Condition
      Error in `serp_sort()`:
      ! Specify at least one variable to sort by, as a character string (e.g., serp_sort(df, "Region", "Division")).
      x Must be of type 'character', not 'NULL'

---

    Code
      serp_sort(d, 1)
    Condition
      Error in `serp_sort()`:
      ! Specify at least one variable to sort by, as a character string (e.g., serp_sort(df, "Region", "Division")).
      x Must be of type 'character', not 'double'

---

    Code
      serp_sort(d, "a", "nope")
    Condition
      Error in `serp_sort()`:
      ! Assertion on 'colnames(.data)' failed: Names must include the elements {'a','nope'}, but is missing elements {'nope'}.

---

    Code
      serp_sort(as.list(d), "a")
    Condition
      Error in `serp_sort()`:
      ! Assertion on '.data' failed: Must be of type 'data.frame', not 'list'.

---

    Code
      serp_sort(d, "a", naorder = NA)
    Condition
      Error in `serp_sort()`:
      ! Assertion on 'naorder' failed: May not be NA.

---

    Code
      serp_sort(d, "a", sortID = "yes")
    Condition
      Error in `serp_sort()`:
      ! Assertion on 'sortID' failed: Must be of type 'logical flag', not 'character'.

# serp_sort errors clearly if a sort group column already exists

    Code
      serp_sort(d, "a", "b")
    Condition
      Error in `serp_sort()`:
      ! The data already has a column named 'sortSerp1', which is needed for sorting. Rename or remove that column first.
      x Names must be disjunct from {'sortSerp1'}, but has elements {'sortSerp1'}

