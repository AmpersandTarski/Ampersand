import json, sys, collections
p = json.load(open(sys.argv[1] + '/populations.json'))
ifcs = [i['name'] for i in json.load(open(sys.argv[1] + '/interfaces.json')) if not i['name'].startswith('PrototypeContext')]
links = []
for rel in p.get('links', p if isinstance(p, list) else []):
    n = rel.get('relation', '')
    if 'ifcRoles' in n:
        links += rel.get('links', [])
roles = collections.defaultdict(set)
for l in links:
    roles[l.get('src')].add(l.get('tgt'))
print('interfaces in model:', len(ifcs))
print('with FOR:', sum(1 for i in ifcs if roles.get(i)), 'without FOR:', sum(1 for i in ifcs if not roles.get(i)))
c = collections.Counter(r for i in ifcs for r in roles.get(i, ()))
print('per role:', dict(c))
print('by number of roles:', dict(sorted(collections.Counter(len(roles.get(i, ())) for i in ifcs).items())))
human = ['Sectormedewerker', 'FAB', 'Contentbeheerder', 'Publiek']
print('only one human role:', sum(1 for i in ifcs if len(roles.get(i, set()) & set(human)) == 1))
