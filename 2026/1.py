from collections import Counter
from functools import reduce

def do_thing(xs):
    return reduce(lambda x, y: x * y, [val for (val, _) in xs])

counter = Counter()
with open("1.txt", "r") as fp:
    for line in fp.readlines():
        x = int(line)
        counter[x] = counter.get(x, 0) + 1

print("Round 1: ", do_thing(counter.most_common(3)))
print("Round 2: ", do_thing(counter.most_common()[:-4:-1]))
