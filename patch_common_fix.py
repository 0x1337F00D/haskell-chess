import re

with open("src/Chess/Core/Rules/Common.hs", "r") as f:
    code = f.read()

# Add import for fromTSquare, fromTPieceType
import_str = "import Chess.Core.Move.Internal\n"
if "import Chess.Core.Move.Internal" not in code:
    code = code.replace("import Chess.Core.Game.Internal\n", "import Chess.Core.Game.Internal\n" + import_str)

with open("src/Chess/Core/Rules/Common.hs", "w") as f:
    f.write(code)

print("Patched!")
