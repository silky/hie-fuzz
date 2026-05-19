module D12_Unicode where

-- Limit test: source contains multibyte UTF-8 characters BEFORE the body
-- we're mutating. Our line/col→byte translation assumes ASCII (1 col is 1
-- byte), so any mutation whose span lies on the same line as a multibyte
-- character will be off by N bytes per multibyte char.
--
-- Mitigation in v1: keep multibyte content on its own line. Targeting
-- `target` should still work because its line is plain ASCII. If we instead
-- targeted `motto`, the splice would land in the wrong byte range.
motto :: String
motto = "café 🙂"

target :: Int
target = 10 + 5
