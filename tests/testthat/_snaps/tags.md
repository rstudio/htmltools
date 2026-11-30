# Hanging commas don't break things

    Code
      err_comma_multiple
    Output
      <error/rlang_error>
      Error in `dots_list()`:
      ! Argument 2 can't be empty.

---

    Code
      err_comma_leading
    Output
      <error/rlang_error>
      Error in `dots_list()`:
      ! Argument 1 can't be empty.

# html render method

    Code
      as.character(obj)
    Output
      [1] "<span>example</span>"

---

    Code
      as.character(spanExtra)
    Output
      [1] "<span class=\"extra\">example</span>"

---

    Code
      as.character(divExtra)
    Output
      [1] "<div class=\"extra\">example</div>"

---

    Code
      as.character(spanExtended)
    Output
      [1] "<span>\n  example\n  <strong>bold text</strong>\n</span>"

---

    Code
      as.character(tagFuncExt)
    Output
      [1] "<span>example</span>\n<p>test</p>"

---

    Code
      as.character(newObj)
    Output
      [1] "<p>Something else</p>"

