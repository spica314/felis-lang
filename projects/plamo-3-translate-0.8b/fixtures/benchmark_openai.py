"""Measure client-observed TTFT against a running local PLaMo server."""

import argparse
import contextlib
import http.client
import json
import statistics
import time
from pathlib import Path


def measure(port, payload, timeout):
    with contextlib.closing(http.client.HTTPConnection("127.0.0.1", port, timeout=timeout)) as connection:
        start = time.perf_counter_ns()
        connection.request("POST", "/v1/chat/completions", payload, {
            "Content-Type": "application/json",
            "Accept": "text/event-stream",
        })
        response = connection.getresponse()
        if response.status != 200 or response.getheader("Content-Type") != "text/event-stream":
            raise RuntimeError(f"HTTP {response.status}: {response.read().decode(errors='replace')}")

        first = None
        finish = None
        chunks = []
        for line in response:
            if not line.startswith(b"data:"):
                continue
            value = line[5:].strip()
            if value == b"[DONE]":
                if finish is None:
                    raise RuntimeError("stream ended without a finish reason")
                return {
                    "ttft_ms": None if first is None else (first - start) / 1e6,
                    "total_ms": (time.perf_counter_ns() - start) / 1e6,
                    "content_chunks": len(chunks),
                    "output": "".join(chunks),
                    "finish_reason": finish,
                }
            received = time.perf_counter_ns()
            event = json.loads(value)
            if "error" in event:
                raise RuntimeError(event["error"])
            choice = event["choices"][0]
            text = choice["delta"].get("content")
            if text:
                if first is None:
                    first = received
                chunks.append(text)
            if choice["finish_reason"] is not None:
                finish = choice["finish_reason"]
        raise RuntimeError("stream ended before [DONE]")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("input", type=Path)
    parser.add_argument("--port", type=int, default=8080)
    parser.add_argument("--max-tokens", type=int, default=32)
    parser.add_argument("--warmups", type=int, default=3)
    parser.add_argument("--samples", type=int, default=8)
    parser.add_argument("--timeout", type=float, default=30.0)
    args = parser.parse_args()
    if args.warmups < 0 or args.samples < 1 or args.timeout <= 0:
        parser.error("use nonnegative warmups, positive samples and a positive timeout")
    if not 1 <= args.max_tokens <= 32768:
        parser.error("--max-tokens must be within 1..32768")
    payload = json.dumps({
        "model": "plamo-3-translate-0.8b",
        "messages": [{"role": "user", "content": args.input.read_text(encoding="utf-8")}],
        "max_tokens": args.max_tokens,
        "stream": True,
    }).encode()

    for _ in range(args.warmups):
        measure(args.port, payload, args.timeout)
    samples = [measure(args.port, payload, args.timeout) for _ in range(args.samples)]
    first = [sample["ttft_ms"] for sample in samples if sample["ttft_ms"] is not None]
    print(json.dumps({
        "median_ttft_ms": statistics.median(first) if first else None,
        "median_total_ms": statistics.median(s["total_ms"] for s in samples),
        "samples_without_content": len(samples) - len(first),
        "samples": samples,
    }, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
