hyperfine \
  "calibre run test.cal" \
  "calibre run builtin.cal" \
  "calibre run --backend jit builtin.cal" \
  "calibre run --backend jit test.cal" \
  "calibre run --backend aot builtin.cal" \
  "calibre run --backend aot test.cal" \
  "rustpython test.py" \
  "edge run test.py" \
  "python test.py" \
  --warmup 3