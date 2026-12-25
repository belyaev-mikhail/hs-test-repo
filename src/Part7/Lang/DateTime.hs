module Part7.Lang.DateTime (validateDateTime) where

import Control.Monad (when)
import Data.Time (Day, ParseTime, TimeOfDay(..), addDays, defaultTimeLocale, parseTimeM, toGregorian)

validateDateTime :: String -> Either String String
validateDateTime raw = do
  case raw of
    _:_:':':_ -> checkTime Nothing raw
    _ -> do
      let (date, rest) = splitAt 10 raw
      day <- parseField "date" "%Y-%m-%d" date
      case rest of
        [] -> pure ()
        _:time -> checkTime (Just day) time
  pure raw

parseField :: ParseTime a => String -> String -> String -> Either String a
parseField field format input =
  maybe (Left ("Invalid " ++ field ++ ": " ++ input)) Right
    (parseTimeM False defaultTimeLocale format input)

checkTime :: Maybe Day -> String -> Either String ()
checkTime day input = do
  let (clock, zone) = break (`elem` "Zz+-") input
      whole = takeWhile (/= '.') clock
      format = if length whole == 5 then "%H:%M" else "%H:%M:%S"
  time <- parseField "time" format whole
  offset <- case zone of
    "" -> pure Nothing
    "Z" -> pure (Just 0)
    "z" -> pure (Just 0)
    sign:hm -> do
      minutes <- minuteOfDay <$> parseField "UTC offset" "%H:%M" hm
      pure (Just (if sign == '-' then -minutes else minutes))
  when (todSec time == 60 && not (validLeapSecond day (minuteOfDay time) offset)) $
    Left ("Invalid leap second: " ++ input)

minuteOfDay :: TimeOfDay -> Int
minuteOfDay t = 60 * todHour t + todMin t

minutesPerDay, lastMinute :: Int
minutesPerDay = 24 * 60
lastMinute = minutesPerDay - 1

validLeapSecond :: Maybe Day -> Int -> Maybe Int -> Bool
validLeapSecond Nothing _ _ = True
validLeapSecond (Just day) minute Nothing =
  leapDay day || (minute < lastMinute && leapDay (addDays (-1) day))
validLeapSecond (Just day) minute (Just offset) =
  utcMinute == lastMinute && leapDay (addDays (fromIntegral shift) day)
  where
    (shift, utcMinute) = (minute - offset) `divMod` minutesPerDay

leapDay :: Day -> Bool
leapDay day = case toGregorian day of
  (year, 6, 30) -> year `elem` [1972, 1981, 1982, 1983, 1985, 1992, 1993, 1994, 1997, 2012, 2015]
  (year, 12, 31) -> year `elem`
    [1972, 1973, 1974, 1975, 1976, 1977, 1978, 1979, 1987, 1989, 1990, 1995, 1998, 2005, 2008, 2016]
  _ -> False
