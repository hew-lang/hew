# Package archive fuzz testing

`fuzz_unpack` unpacks package archives as `hew pkg` does after a download.
The first byte picks compressed bytes as they are, or a list of tar entries
that the harness writes with valid checksums.

A refused archive must leave nothing behind, an accepted one must stay inside
its directory, and packing and unpacking it again must not change it.

```bash
cd tools/hew-pkg/fuzz
cargo fuzz run -s none fuzz_unpack corpus/fuzz_unpack seeds/fuzz_unpack -- \
  -dict=dicts/fuzz_unpack.dict -rss_limit_mb=1024 -timeout=10 -max_total_time=600
```

It unpacks into `/dev/shm`, because every unpacked file is synced to disk.
