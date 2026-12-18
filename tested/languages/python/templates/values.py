"""Minimal RPC language in JSON to send data from the tests to the judge."""

import io
import math
import sys

# Every execution imports this module and most need none of these, while importing them takes
# milliseconds: they are loaded on first use.
lazy import dataclasses
lazy import decimal
lazy import json
lazy import traceback

# If the users make data too large, it should crash on memory issues, or other
# resource limitations, not a crash in the encoding of values.
sys.set_int_max_str_digits(0)


def encode(value):
    diagnostic = None
    if value is None:
        type_ = "nothing"
        data_ = value
    elif isinstance(value, str):
        type_ = "text"
        data_ = value
    elif isinstance(value, bool):
        type_ = "boolean"
        data_ = value
    elif isinstance(value, int):
        type_ = "bigint"
        data_ = value
    elif isinstance(value, float):
        type_ = "real"
        if math.isnan(value):
            data_ = "nan"
        elif math.isfinite(value):
            data_ = value
        elif value < 0:
            data_ = "-inf"
        else:
            data_ = "inf"
    elif isinstance(value, list):
        type_ = "list"
        data_ = [encode(x) for x in value]
    elif isinstance(value, tuple):
        type_ = "tuple"
        data_ = [encode(x) for x in value]
    elif isinstance(value, set):
        type_ = "set"
        data_ = [encode(x) for x in value]
    elif isinstance(value, dict):
        type_ = "dictionary"
        data_ = [{"key": encode(k), "value": encode(v)} for k, v in value.items()]
    # last, so that the collections above do not load decimal
    elif isinstance(value, decimal.Decimal):
        type_ = "fixed_precision"
        if math.isnan(value):
            data_ = "nan"
        elif math.isfinite(value):
            data_ = str(value)
        elif value < 0:
            data_ = "-inf"
        else:
            data_ = "inf"
    else:
        type_ = "unknown"
        data_ = str(value)
        diagnostic = str(type(value))

    return {"data": data_, "type": type_, "diagnostic": diagnostic}


def send_value(stream, value):
    """Send a value to the given stream."""
    json.dump(encode(value), stream)


def send_exception(stream, exception):
    if exception is None:
        return
    tracer = io.StringIO()
    traceback.print_tb(exception.__traceback__, file=tracer)
    data = {
        "message": str(exception),
        "stacktrace": f"{exception.__class__.__name__}: {exception}\n"
        f"{tracer.getvalue()}",
        "type": exception.__class__.__name__,
    }
    json.dump(data, stream)


_TEXT_FIELDS = ("readable_expected", "readable_actual", "dsl_expected", "dsl_actual")


def _encode_dataclass(o):
    if dataclasses.is_dataclass(o) and not isinstance(o, type):
        data = dataclasses.asdict(o)
        # TESTed only accepts text here, but an evaluator may pass a student's value.
        for key in _TEXT_FIELDS:
            if data.get(key) is not None:
                data[key] = str(data[key])
        return data
    raise TypeError(f"Object of type {type(o).__name__} is not JSON serializable")


def send_evaluated(stream, r):
    json.dump(r, stream, default=_encode_dataclass)
