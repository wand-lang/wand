## 0.117.0 - 2026-11-28

This release makes a space before a constructor's bracket mean nothing. A pattern that was valid before can now be an error.

### Changed

- A space before a constructor's bracket no longer changes what the bracket means. What is in the bracket and the declaration decide. The last two lines below were errors, and now run (#231):

  ```
  type Point(x: Int, y: Int)
  let p = Point (x = 1, y = 2)
  match Some p.x with | Some(n) -> n | None -> 0
  ```

- In a pattern, a constructor with named fields refuses a payload in a bracket against its name too. `Count(_)` matched a record of one field by position. Write the field: `Count(n = _)` (#231):

  ```
  type Count(n: Int)
  match Count(n = 4) with | Count(_) -> 1
  ```
