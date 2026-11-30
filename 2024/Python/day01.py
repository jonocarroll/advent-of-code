with open('/Users/jono/Projects/advent-of-code/2024/R/inst/input01.txt') as file:
    _left, _right = zip(*[map(int, line.split()) for line in file])
    print(sum(abs(x - y) for x, y in zip(sorted(_left), sorted(_right))))
    