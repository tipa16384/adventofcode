data = 'bobbvyororrybbyyyyvvbrobrborrbrybvbbryryrobbryvboyvyrbrbvbyryvvrrbrrybbryryyobrrvrvrbrbyoybbrryoroyvvyyyvyyyyyybyrrrbyvroryyybyyybbybyovyvyyryrrobryvryryyyrryrooyoborvyvrvryrrrryrbrrrybryvrrryryborvrvyvryobryrroroyrryoobvyborybryyoybryoybyrororbyorrbroybbrvybryyyoryryoyrroyorvryoyvyroorrrrobrvvrobvbryyobrobbryyybrrvybrrryryybovorrbryorbrorobbrbbyoybvooyvrvrbyobrrybyyoybrrvryvobborvbrbbybvryrbbrryyyorvoyorbrbyybbyrrbyobybvvobbbrorrbvvrrybbyobvvyvoybyyryorboyybrroorrbrrrbbyvbyrrbobybryvorryoyrrvrryrrrrbbvvryyrrvybbbyybbrbyyvoyyobryybvoyyyrbyvorryyrybvbbyyovyyyoovrobrbyooryybybbrbyryrbbrybyyvyyrrbrbbbbbybyrbroyyyobyrrrbvrbrrvvbboyrbyyrvbovrrrvryyrryybryyorrvyborbbyoyoyyyrvrryyybbyrvvorybryyvbobrbyyrrybybvobbyyryoyyybbyooryrovrrvbvvrovoybyvybyryyyvyrbyyyrobrbbyrybybboyyyrryovoyybrrrroyoyoybryybryrryrrborrrvvrbobrybrvrvvyyrrvobyryyyryborryyvybobryybvrbvvyyorrryvyybrobyyyryrbbrybrbbyrryybryrrvbroryyorrryyyoyvbovoybyvbryvbyvybbrbyrborrbbvryvorrbybbrvorbbyrrovrroybyrob'

xlat = { 'r': 0, 'o': 1, 'y': 2, 'g': 3, 'b': 4, 'v': 5 }
colors = len(xlat)

def travel(doody): # doody is iterable
    pos = 0

    for x in doody:
        pos += (xlat[x] - pos - 1) % colors + 1

    return pos

print ("Part 1:", travel(data))
print ("Part 2:", travel(sorted(data, key = lambda x: (colors - xlat[x]) % colors)))

z = sum(data.count(x)*6 for x in xlat) - 5
print ("Part 3:", z)

z = 6 * len(data) - 5
print ("Part 4:", z)
