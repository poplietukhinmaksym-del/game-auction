# Game Auction: імпорт подій із CSV (Railway-Oriented Programming)

Scala 2.13 + ScalaTest. Домен: аукціон ігрових предметів.

## Формат журналу (`event,p1,p2,p3,p4`)

| event        | p1    | p2            | p3       | p4                  |
|--------------|-------|---------------|----------|---------------------|
| `LOT_LISTED` | lotId | startingPrice | minStep  | buyoutPrice (опц.)  |
| `BID`        | lotId | player        | amount   | -                   |
| `REFUND`     | lotId | player        | amount   | -                   |
| `BUYOUT`     | lotId | player        | price    | -                   |

Рядок розбивається `split(",", -1)` і доповнюється до 5 колонок. Заголовок `event,p1,p2,p3,p4` пропускається.

## Генерація журналу (500 000 рядків)

```
cd scripts
python generate_auction_log.py --rows 500000 --seed 42
```
Результат: `generated/auction_events.csv`. Генератор друкує очікувані кількості: ~5% синтаксично
зіпсованих рядків і невелика частка заборонених операцій, які парсяться, але відхиляються правилами.

## Запуск

```
sbt test
sbt "runMain auction.ImportMain generated/auction_events.csv"
sbt "runMain auction.Main"          # демо одного лота
```

## Архітектура (ROP)

1. `EventParser.parseLine: String => Either[ParseError, LogEvent]`; smart constructors `LotId.from`, `PlayerName.from`, `Fields.gold`.
2. `EventImporter.parseAll`: `partitionMap` ділить рядки на `LineError` і `NumberedEvent`.
3. `EventImporter.replay`: `foldLeft` по подіях, `AuctionHouse.handle: Either[AuctionError, AuctionHouse]`. Заборонена операція = `Left`, стан не змінюється, порушення збирається в `RuleViolation`.
4. Аналітика та інваріанти: `AuctionHouse` (топ лотів і гравців, оборот, золото в escrow), `Auction.invariantViolations`.

Інваріанти: збереження золота (сума ставок = повернено + утримується), мінімальний крок між ставками, усі повернення підтверджені в журналі.
