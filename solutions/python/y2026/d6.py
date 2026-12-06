test_inputs = [
    ('example1', '''\
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3''', [
        ('p1', 6)
    ])
]

from collections import defaultdict
import graphviz

def p1(ip: str) -> None:
    graph: defaultdict[int, set[int]] = defaultdict(set)

    for line in ip.splitlines():
        key, values = line.split('-')
        key_int = int(key)
        value_ints = [int(v) for v in values.split(',')]

        for value_int in value_ints:
            graph[key_int].add(value_int)
            #graph[value_int].add(key_int)


    g = graphviz.Graph()

    for k, vs in graph.items():
        g.node(str(k), label=str(k))

        for v in vs:
            g.node(str(v), label=str(v))
            g.edge(str(k), str(v))

    g.render('solutions/python/y2026/d26.gv', view=True)
