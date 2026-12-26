"""Finite model of one shared scalar slot after structural unification.

Run with python3 docs/internal/inference-context.py. No compiler or parser.
Each event is an independent statement or an observation. An exact demand
comes from an unconditional, invariant use. A route is an overload with
one exact parameter for each width. A literal is an integer in 0..255.
"""

from dataclasses import dataclass, replace
from itertools import product

TYPES = ("u8", "i32", "i64")
EVENTS = [("alias", None), ("print", None), ("route", None)] + list(
    product(("exact", "consume", "write"), TYPES)
)


@dataclass(frozen=True)
class Slot:
    kind: str  # empty, literal, product, fixed
    ty: str | None = None
    guarded: bool = False


class Reject(Exception):
    pass


def advance(slot, event, future):
    action, target = event
    if action == "alias":
        return slot
    if action in ("route", "print"):
        if slot.ty:
            return slot
        if slot.kind == "empty":
            # Only a straight-line independent witness can cross this read.
            for op, ty in future:
                if op == "alias":
                    continue
                if op == "exact":
                    return replace(slot, ty=ty)
                break
            raise Reject
        return replace(slot, ty="i32", guarded=slot.kind == "product")
    if not slot.ty:
        return replace(slot, ty=target)
    if action == "exact" and target != slot.ty:
        raise Reject
    if action == "consume" and (TYPES.index(slot.ty) > TYPES.index(target)
                               or slot.guarded and slot.ty != target):
        raise Reject
    if action == "write" and TYPES.index(target) > TYPES.index(slot.ty):
        raise Reject
    return slot


def run(start, events):
    slot, reads = start, []
    for i, event in enumerate(events):
        slot = advance(slot, event, events[i + 1:])
        if event[0] in ("route", "print"):
            reads.append((i, slot.ty))
    # Return an open prefix as open. End-of-body defaulting is separate.
    return slot, tuple(reads)


def arms(start, left, right):
    a, _ = run(start, left)
    b, _ = run(start, right)
    if a.ty and b.ty and a.ty != b.ty:
        raise Reject
    return replace(start, ty=a.ty or b.ty, guarded=a.guarded or b.guarded)


def attempt(f, *args):
    try:
        return f(*args)
    except Reject:
        return None


def require(condition, witness):
    if not condition:
        raise AssertionError(witness)


def check():
    wide, low = ("consume", "i64"), ("consume", "u8")
    show, route = ("print", None), ("route", None)
    mul, literal, empty = Slot("product"), Slot("literal"), Slot("empty")
    require(attempt(run, mul, [wide, low]) is None, "prefix_low")
    require(run(mul, [low, wide])[0].ty == "u8", "prefix_rev")
    require(attempt(run, mul, [show, wide]) is None, "print_first")
    require(run(literal, [route, wide])[1] == ((0, "i32"),), "plain literal")
    require(run(mul, [wide, route])[1] == ((1, "i64"),), "local_route_rev")
    require(attempt(run, empty, [route]) is None, "route_result")
    require(run(empty, [route, ("exact", "i64")])[1] == ((0, "i64"),), "route_anchor")
    require(attempt(run, empty, [("write", "i32"), route, ("exact", "i64")]) is None,
            "typed push before exact demand")
    require(attempt(arms, mul, [wide], [low]) is None, "different branches")
    require(arms(mul, [wide], []).ty == "i64", "one open branch")

    prefixes = closed = swaps = 0
    for start in (empty, literal, mul, *(Slot("fixed", t) for t in TYPES)):
        for events in product(EVENTS, repeat=4):
            prefixes += 1
            before = attempt(run, start, events[:-1])
            after = attempt(run, start, events)
            if before and after and before[0].ty:
                closed += 1
                require(before[0].ty == after[0].ty, (start, events))
                require(after[1][:len(before[1])] == before[1], (start, events))
            swaps += 1
            left, right = events[:2], events[2:]
            require(attempt(arms, start, left, right) == attempt(arms, start, right, left),
                    (start, left, right))
    print(f"{prefixes} extensions, {closed} successful with closed prefix, {swaps} arm swaps")


if __name__ == "__main__":
    check()
