import sys

size = int(sys.argv[1])

myset1 = {f"x{i*1000}" for i in range(0, size)}
myset2 = {f"x{i*1000+1}" for i in range(0, size)}

res = None
for i in range(0, 10000):
    res = myset1 - myset2
