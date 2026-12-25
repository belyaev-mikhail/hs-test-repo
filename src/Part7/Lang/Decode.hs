module Part7.Lang.Decode (decodeKey, decodeString) where

import Data.Char (chr)
import Numeric (readHex)

decodeKey :: String -> Either String String
decodeKey s@('"':_) = decodeString s
decodeKey s@('\'':_) = decodeString s
decodeKey s = Right s

decodeString :: String -> Either String String
decodeString [] = Left "Missing string delimiter"
decodeString s@(quote:_)
  | quote == '\'' = Right body
  | otherwise = unescape body
  where
    multiline = take 3 s == replicate 3 quote
    width = if multiline then 3 else 1
    inner = take (length s - 2 * width) (drop width s)
    body = case inner of
      '\r':'\n':rest | multiline -> rest
      '\n':rest | multiline -> rest
      _ -> inner

unescape :: String -> Either String String
unescape [] = Right []
unescape ('\\':c:rest)
  | c `elem` " \t\r\n" = unescape (dropWhile (`elem` " \t\r\n") rest)
  | Just n <- lookup c [('x', 2), ('u', 4), ('U', 8)] =
      let (digits, suffix) = splitAt n rest
      in case readHex digits :: [(Integer, String)] of
           [(v, "")] | v <= 0x10ffff && (v < 0xd800 || v > 0xdfff) ->
             (chr (fromInteger v) :) <$> unescape suffix
           _ -> Left ("Invalid Unicode scalar: " ++ digits)
  | Just decoded <- lookup c (zip "\"\\befnrt" "\"\\\b\ESC\f\n\r\t") =
      (decoded :) <$> unescape rest
  | otherwise = Left ("Unknown escape: " ++ [c])
unescape (c:rest) = (c :) <$> unescape rest
