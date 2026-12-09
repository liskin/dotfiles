#!/usr/bin/env python3

# generate a background similar to the fbsetroot invocation in ~/bin/.xlayout/post.sh

from PIL import Image

mod = 15
red = 24
green = 24
blue = 24

img = Image.new("RGB", (mod, mod), (0, 0, 0))

for y in range(mod):
    for x in range(mod):
        if x == 0 or y == 0:
            img.putpixel((x, y), (red, green, blue))

img.save(f"fbsetroot_mod{mod}_{red:02x}{green:02x}{blue:02x}.png")
