#!/usr/bin/env python3
import argparse
import os
import random
from collections import Counter

HEADER = "event,p1,p2,p3,p4"
PLAYERS = [f"player{n:03d}" for n in range(1, 201)]


def generate(rows, seed, bad_ratio, rule_ratio):
    rng = random.Random(seed)
    n_bad = round(rows * bad_ratio)
    target_ok = rows - n_bad  
    lines, stats = [], Counter()
    active, closed = [], [] 
    next_id = 1

    def new_lot():
        nonlocal next_id
        start = rng.choice([50, 100, 200, 500, 1000])
        step = rng.choice([5, 10, 25, 50])
        buyout = start * rng.randint(5, 20) if rng.random() < 0.5 else None
        lot = dict(id=f"L{next_id:06d}", start=start, step=step, buyout=buyout, cur=None, leader=None)
        next_id += 1
        active.append(lot)
        lines.append(f"LOT_LISTED,{lot['id']},{start},{step},{buyout if buyout else ''}")
        stats["LOT_LISTED"] += 1

    def other_player(exclude):
        while True:
            p = rng.choice(PLAYERS)
            if p != exclude:
                return p

    def violation():
        """Один рядок, який парситься, але має бути відхилений правилами."""
        kinds = ["low", "self", "closed", "no_buyout", "reach_buyout", "unknown_lot", "orphan_refund"]
        kind = rng.choice(kinds)
        lot = rng.choice(active) if active else None
        if kind == "low" and lot:
            floor = (lot["cur"] + lot["step"]) if lot["cur"] else lot["start"]
            lines.append(f"BID,{lot['id']},{other_player(lot['leader'])},{floor - 1},")
            stats["viol:BidTooLow"] += 1
        elif kind == "self" and lot and lot["leader"]:
            lines.append(f"BID,{lot['id']},{lot['leader']},{lot['cur'] + lot['step']},")
            stats["viol:AlreadyLeading"] += 1
        elif kind == "closed" and closed:
            lines.append(f"BID,{rng.choice(closed)},{rng.choice(PLAYERS)},{rng.randint(1, 5000)},")
            stats["viol:AuctionClosed"] += 1
        elif kind == "no_buyout":
            cands = [l for l in active if l["buyout"] is None]
            if not cands:
                return violation_fallback()
            lot = rng.choice(cands)
            lines.append(f"BUYOUT,{lot['id']},{rng.choice(PLAYERS)},{rng.randint(1000, 9000)},")
            stats["viol:NoBuyoutAvailable"] += 1
        elif kind == "reach_buyout":
            cands = [l for l in active if l["buyout"]]
            if not cands:
                return violation_fallback()
            lot = rng.choice(cands)
            lines.append(f"BID,{lot['id']},{other_player(lot['leader'])},{lot['buyout']},")
            stats["viol:BidReachesBuyout"] += 1
        elif kind == "unknown_lot":
            lines.append(f"BID,L9{rng.randint(10000, 99999)},{rng.choice(PLAYERS)},{rng.randint(50, 500)},")
            stats["viol:UnknownLot"] += 1
        elif kind == "orphan_refund" and lot:
            lines.append(f"REFUND,{lot['id']},{rng.choice(PLAYERS)},{rng.randint(1, 5000)}7,")
            stats["viol:UnexpectedRefund"] += 1
        else:
            return violation_fallback()

    def violation_fallback():
        lines.append(f"BID,L9{rng.randint(10000, 99999)},{rng.choice(PLAYERS)},{rng.randint(50, 500)},")
        stats["viol:UnknownLot"] += 1

    def buyout(lot):
        buyer = rng.choice(PLAYERS)
        lines.append(f"BUYOUT,{lot['id']},{buyer},{lot['buyout']},")
        stats["BUYOUT"] += 1
        if lot["leader"]:
            lines.append(f"REFUND,{lot['id']},{lot['leader']},{lot['cur']},")
            stats["REFUND"] += 1
        active.remove(lot)
        closed.append(lot["id"])
        if len(closed) > 200:
            closed.pop(0)

    while len(lines) < target_ok:
        remaining = target_ok - len(lines)
        if len(active) < 30 or rng.random() < 0.02:
            new_lot()
            continue
        if rng.random() < rule_ratio:
            violation()
            continue
        lot = rng.choice(active)
        if rng.random() < 0.01:     
            active.remove(lot)
            continue
        nxt = (lot["cur"] + lot["step"]) if lot["cur"] else lot["start"]
        needs_two = lot["leader"] is not None
        if lot["buyout"] and (nxt >= lot["buyout"] or rng.random() < 0.03):
            if lot["leader"] and remaining < 2:
                new_lot()
                continue
            buyout(lot)
            continue
        if needs_two and remaining < 2:
            new_lot()
            continue
        amount = nxt + rng.choice([0, 0, 0, lot["step"], 2 * lot["step"], 5 * lot["step"]])
        if lot["buyout"] and amount >= lot["buyout"]:
            amount = nxt
        player = other_player(lot["leader"])
        lines.append(f"BID,{lot['id']},{player},{amount},")
        stats["BID"] += 1
        if lot["leader"]:
            lines.append(f"REFUND,{lot['id']},{lot['leader']},{lot['cur']},")
            stats["REFUND"] += 1
        lot["cur"], lot["leader"] = amount, player

    def bad_line():
        lot, p, a = f"L{rng.randint(1, 999):06d}", rng.choice(PLAYERS), rng.randint(10, 999)
        kind = rng.choice(["cols", "event", "nan", "neg", "player", "lot", "missing", "extra", "garbage", "blank"])
        stats["bad:" + kind] += 1
        return {
            "cols": f"BID,{lot},{p},{a},,extra",
            "event": f"{rng.choice(['BIDD', 'SELL', 'bid', 'CANCEL'])},{lot},{p},{a},",
            "nan": f"BID,{lot},{p},{rng.choice(['abc', '12.5', '1e3', '--'])},",
            "neg": f"BID,{lot},{p},{rng.choice(['-50', '0'])},",
            "player": f"BID,{lot},,{a},",
            "lot": f"BID,{rng.choice(['L 12!', '', 'lot#1'])},{p},{a},",
            "missing": f"BID,{lot},{p},,",
            "extra": f"REFUND,{lot},{p},{a},xyz",
            "garbage": "###corrupted###",
            "blank": "",
        }[kind]

    bad_slots = set(rng.sample(range(rows), n_bad))
    ok_iter = iter(lines)
    out = [bad_line() if i in bad_slots else next(ok_iter) for i in range(rows)]
    return out, stats


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--rows", type=int, default=500000)
    ap.add_argument("--seed", type=int, default=42)
    ap.add_argument("--bad-ratio", type=float, default=0.05)
    ap.add_argument("--rule-ratio", type=float, default=0.005)
    ap.add_argument("--no-header", action="store_true")
    ap.add_argument("--out", default=os.path.join(os.path.dirname(__file__), "..", "generated", "auction_events.csv"))
    a = ap.parse_args()

    out, stats = generate(a.rows, a.seed, a.bad_ratio, a.rule_ratio)
    os.makedirs(os.path.dirname(os.path.abspath(a.out)), exist_ok=True)
    with open(a.out, "w", encoding="utf-8", newline="\n") as f:
        if not a.no_header:
            f.write(HEADER + "\n")
        f.write("\n".join(out) + "\n")
    bad = sum(v for k, v in stats.items() if k.startswith("bad:"))
    viol = sum(v for k, v in stats.items() if k.startswith("viol:"))
    print(f"written {len(out)} rows -> {os.path.abspath(a.out)}")
    print(f"expected: syntactically bad = {bad}, rule violations = {viol}")
    for k in sorted(stats):
        print(f"  {k:24s} {stats[k]}")


if __name__ == "__main__":
    main()
