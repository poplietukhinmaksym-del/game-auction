# Game Auction: імпорт подій із CSV (Railway-Oriented Programming)

Scala 2.13 + ScalaTest. Домен: аукціон ігрових предметів.

## Формат журналу (`event,p1,p2,p3,p4`)

| event        | p1    | p2            | p3       | p4                  |
|--------------|-------|---------------|----------|---------------------|
| `LOT_LISTED` | lotId | startingPrice | minStep  | buyoutPrice (опц.)  |
| `BID`        | lotId | player        | amount   | -                   |
| `REFUND`     | lotId | player        | amount   | -                   |
| `BUYOUT`     | lotId | player        | price    | -                   |

## Генерація журналу (500 000 рядків)

```
python generate_auction_log.py --rows 500000 --seed 42 --out ..\testdata\variant_NN_auction_items.csv
```

## Запуск

```
sbt test
sbt "runMain auction.ImportMain generated/auction_events.csv"
sbt "runMain auction.Main"          # демо одного лота
```
