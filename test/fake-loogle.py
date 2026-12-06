#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-only
"""A stand-in for `loogle --json --interactive', for Nael's tests.

It follows Loogle's protocol: print "Loogle is ready.", then answer
each line of stdin with one line of JSON, and exit on an empty line.

Environment:
  FAKE_LOOGLE_READY_DELAY  seconds to wait before the ready line
  FAKE_LOOGLE_FAIL         if set, write it to stderr and exit 1
                           before the ready line
  FAKE_LOOGLE_LOG          file to which each query received is appended

Queries:
  slow:...   answer after 0.5 s
  crash      write "fake crash" to stderr and exit 2
  err...     answer with Loogle's error shape
  anything   one hit named after the query, whose doc is argv
"""

import json
import os
import sys
import time


def main():
    fail = os.environ.get("FAKE_LOOGLE_FAIL")
    time.sleep(float(os.environ.get("FAKE_LOOGLE_READY_DELAY", "0")))
    if fail:
        sys.stderr.write(fail + "\n")
        sys.stderr.flush()
        sys.exit(1)
    print("Some progress output")
    print("Loogle is ready.", flush=True)
    log = os.environ.get("FAKE_LOOGLE_LOG")
    for line in sys.stdin:
        query = line.strip()
        if not query:
            break
        if log:
            with open(log, "a", encoding="utf-8") as f:
                f.write(query + "\n")
        if query == "crash":
            sys.stderr.write("fake crash\n")
            sys.stderr.flush()
            sys.exit(2)
        if query.startswith("slow:"):
            time.sleep(0.5)
        if query.startswith("err"):
            answer = {"error": "unknown identifier '%s'" % query,
                      "heartbeats": 0, "suggestions": ['"%s"' % query]}
        else:
            answer = {"count": 1, "header": "Found 1.\n", "heartbeats": 1,
                      "hits": [{"name": query, "type": " : Nat",
                                "module": "Fake.Module",
                                "doc": " ".join(sys.argv[1:])}]}
        print(json.dumps(answer, ensure_ascii=False), flush=True)


main()
