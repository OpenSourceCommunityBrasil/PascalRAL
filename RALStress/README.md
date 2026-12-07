# RALStress

A stress tool for HTTP servers, agnostic of the framework under test. It raises the number of concurrent users in steps (a closed loop: each user keeps one request in flight) until the server fails a request or the ceiling is held, and reports the highest concurrency without error, the throughput and the latency percentiles.

It is written in Free Pascal and uses the sockets, TLS and nghttp2/msquic bindings of PascalRAL 2.0 (`RALNetPackage`, `nghttp2ral`), but it measures any server that speaks the protocol.

## Protocols

| `--protocol` | what it speaks | notes |
|---|---|---|
| `http1`, `https1` | HTTP/1.1, plain and over TLS | |
| `h2` | HTTP/2 over TLS (ALPN); a server that answers HTTP/1.1 is measured as `https1` and the summary says so | needs nghttp2 |
| `h2c` | HTTP/2 without TLS, prior knowledge | needs nghttp2 |
| `ralquic` | the QUIC of PascalRAL (ALPN `ralq1`), one frame per stream | only RAL servers speak it; needs msquic (`RALSTRESS_MSQUIC` names the library when it is not on the library path) |
| `h3` | HTTP/3 through libcurl built with ngtcp2 and nghttp3, one multi handle (one QUIC connection) per thread | `RALSTRESS_LIBCURL` names the library; the system libcurl usually has no HTTP/3. A server that closes the connection after N requests (nginx `keepalive_requests`) fails the step |
| `fake` | a simulated server, for tests | |

With `h2`, `h2c` and `ralquic`, users are streams: K connections each carry up to `--streams` streams in flight (default 100, capped by what the server announces).

## Usage

```
ralstress <url> [options]
ralstress --host=H --port=P [--path=/ping] [--protocol=P] [options]
ralstress --read-json=report.json
```

The common options: `--start`, `--step` (absolute or `50%`), `--max`, `--step-time`, `--hold`, `--timeout`, `--threads`, `--expect`/`--no-check-body`, `--method`, `--header`, `--insecure`, `--server-name`, `--tolerance`, `--cpu-limit`, `--out=base` (writes `.txt`, `.json`, `.csv` and `.md`), `--profile=file.ini`. `ralstress --help` lists them all.

Exit code: 0 stop criterion reached, 1 interrupted, 2 invalid configuration, 3 client limit.

## What a run does

1. A probe sends one request and checks the status and the body; it records what the server negotiated.
2. Each step opens its users, waits until they have been served once, measures a window and merges the figures. A request belongs to the phase in which it started.
3. The run stops at the first server error (beyond `--tolerance`), when this machine is the limit (descriptors, ports, or CPU above `--cpu-limit`), or when the ceiling is held for `--hold` seconds.
4. The score is `sqrt(concurrency x req/s)` of the best step.

Running the client and the server on one machine makes them compete for the CPU: the summary warns about it, and a comparison between frameworks loses value.

## Layout

- `src/core`: the load base class, histogram, ramp, clock, report (no LCL, no RAL).
- `src/transport`: one unit per protocol (`RALStressHttp1`, `RALStressHttp2`, `RALStressQuic`, `RALStressFake`) and `RALStressLoads`, which picks the load.
- `cli`: the command line (`ralstress`). `gui`: the LCL screen (`ralstressgui`). `tests`: `ralstresstests`. `servers/ral`: `ralping`, a ping server over the RAL engines (`fphttp`, `synopse`, `indy`, `sagui`, `nghttp2`, `msquic`).
- Binaries go to `bin/`.

## Building

With Lazarus (`lazbuild cli/ralstress.lpi`) or `fpc` with the unit paths of `src/core`, `src/transport` and the PascalRAL 2.0 `src` folders.

## Measuring RAL's own engines

```
ralping nghttp2 --port=8000                      # h2c
ralping msquic --port=8443 --tls --cert=c.pem --key=k.pem
ralstress --host=localhost --port=8443 --protocol=ralquic --insecure
```
