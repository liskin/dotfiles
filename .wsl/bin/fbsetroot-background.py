#!/usr/bin/env python3

# generate a background similar to the fbsetroot invocation in ~/bin/.xlayout/post.sh

from PIL import Image

img = Image.new("RGB", (5, 5), (0, 0, 0))

for y in range(5):
    for x in range(5):
        if x == 0 or y == 0:
            img.putpixel((x, y), (0, 32, 0))

img.save("fbsetroot_mod5.png")
