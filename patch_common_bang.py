import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

code = "{-# LANGUAGE BangPatterns #-}\n" + code
code = code.replace("let !c = toColor (colorVal @c)", "let c = toColor (colorVal @c)")

with open("src/Chess/Core/Rules/Common.hs", "w") as f:
    f.write(code)

print("Patched!")
