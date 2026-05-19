module T16_IfFlip where
-- TARGET: pickArm
-- DIMENSION: expression-level mutation of `if c then a else b`
--
-- The walker matches HsIf nodes and emits `ExprHole (IfFlip c t e)` with
-- the three sub-spans. `exprRewrite` reassembles them into
-- `if not (c) then b else a`, parenthesising the negated condition
-- defensively.
--
-- The binding has additional mutable holes (the `>` operator, the literal
-- 0, the two String literals) so the if-flip is one option among several.
-- The EXPECT below asserts we see the flipped form at least once across
-- the sweep.
--
-- EXPECT: =>  pickArm n = if not (n > 0) then "no" else "yes"

pickArm :: Int -> String
pickArm n = if n > 0 then "yes" else "no"
