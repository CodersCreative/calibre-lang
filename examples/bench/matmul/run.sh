hyperfine \
  "calibre run test.cal" \
  "calibre run builtin.cal" \
  "calibre run --backend jit builtin.cal" \
  "calibre run --backend jit test.cal" \
  "rustpython test.py" \
  "edge run test.py" \
  "python test.py" \
  --warmup 3