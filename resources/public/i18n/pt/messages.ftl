### templates???

## Terms aka consistent names

-corp = {$case ->
    [genitive] da Corp
    [accusative] a Corp
    [possessive] da Corp
    *[nominative] a Corp
}

-runner = {$case ->
    [genitive] do Runner
    [accusative] o Runner
    *[nominative] o Runner
}

-archives = Arquivos
-hq = QG
-rd = P&D

-grip = a mão
-heap = a lixeira
-stack = a pilha

-credit = [Credits]
-click = [Click]
-bad-publicity = má publicidade
-tag = marca

-credit-pool = reserva de créditos

## card types

-agenda = agenda
-agenda-plural = agendas
-asset = ativo
-asset-plural = ativos
-event = evento
-event-plural = eventos
-hardware = hardware
-hardware-plural = hardwares
-ice = gelos
-ice-plural = gelos
-ice-type = GELO
-identity = identidade
-identity-plural = identidades
-operation = operação
-operation-plural = operações
-program = programa
-program-plural = programas
-resource = recurso
-resource-plural = recursos
-upgrade = upgrade
-upgrade-plural = upgrades

## damage types

damage-name = {$damage ->
    [meat] dano físico
    [net] dano virtual
    [core] dano letal
    *[other] dano desconhecido
}

## locations

server-name = {$server ->
    [archives] {-archives}
    [hq] {-hq}
    [rd] {-rd}
    *[other] Servidor {$server}
}

## Logical templates

msg_play-card = {$username} joga {$title}.
msg_pay-play-card = {$username} {$payment} para jogar {$title}.
msg_use-card = {$username} usa {$title} para {$do-ability}.
msg_pay-use-card = {$username} {$payment} para usar {$title} para {$do-ability}.
msg_satisfy-card = {$username} {$payment} para satisfazer {$title}.

# join ability framents together naturally
# for example, "$player uses $card to do x and do y and do z" will use [join-with-and]
# like this: "$player uses $card to do x[join-with-and]do y[join-with-and]do z."

join-with-and = {" "}e{" "}
join-list = ,{" "}

## Ability fragments

# generic

do-nothing = não fazer nada
play-card = jogar {$title}
play-card-no-additional-costs =  {$title}, ignorando custos adicionais
select = selecionar {$card-str}

# trashing cards

trash-self = excluir a si mesma
trash-card = excluir {$card-str}
trash-card-at-no-cost = excluir {$card-str} sem custo
trash-n-cards = excluir {$count ->
    [zero] 0 cartas
    [one] 1 carta
    *[other] {$count} cartas
}
trash-cards = excluir {$count ->
    [zero] 0 cartas
    [one] 1 carta ({$card-strs})
    *[other] {$count} cartas ({$card-strs})
}
trash-n-cards-from-hq = excluir {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta do {-hq}
    *[other] {$count} cartas do {-hq}
}
trash-cards-from-hq = excluir {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta ({$card-strs}) do {-hq}
    *[other] {$count} cartas ({$card-strs}) do {-hq}
}

trash-accessed-card = excluir a carta acessada ({$title})
trash-all-cards-in-grip = excluir todas as cartas na {-grip}
trash-all-agendas-by-type = excluir todas {-agenda-plural}
trash-all-assets-by-type = excluir todos {-asset-plural}
trash-all-events-by-type = excluir todos {-event-plural}
trash-all-hardware-by-type = excluir todos {-hardware-plural}
trash-all-ice-by-type = excluir todos {-ice-type}
trash-all-operations-by-type = excluir todas {-operation-plural}
trash-all-resource-by-type = excluir todos {-resource-plural}
trash-all-upgrade-by-type = excluir todos {-upgrade-plural}

trash-all-cards-in-server-at-no-cost = excluir todas as cartas no {$server} sem custo

# credits

gain-credits = ganhar {$count} {-credit}
corp-gains-credits = fazer {-corp(case: "accusative")} ganhar {$count} {-credit}
runner-gains-credits = fazer {-runner(case: "accusative")} ganhar {$count} {-credit}

# drawing cards

draw-cards = comprar {$count ->
    [one] 1 carta
    *[other] {$count} cartas
}

# clicks

gain-clicks = ganhar {$count ->
    [one] [Click]
    *[other] {$count} [Click]
}

lose-clicks = perder {$count ->
    [one] [Click]
    *[other] {$count} [Click]
}

# tags

avoid-tags = evitar {$count ->
    [one] 1 marca
    *[other] {$count} marcas
}
give-tags = dar {-runner(case: "nominative")} {$count ->
    [one] 1 marca
    *[other] {$count} marcas
}
take-tags = receber {$count ->
    [one] 1 marca
    *[other] {$count} marcas
}
remove-tags = remover {$count ->
    [one] 1 marca
    *[other] {$count} marcas
}
remove-all-tags = remover todas as marcas ({$count})

# runner shuffling

shuffle-grip-into-stack = embaralhar { -grip } na { -stack }
shuffle-grip-and-heap-into-stack = embaralhar { -grip } e { -heap } na { -stack }
shuffle-self-into-stack = embaralhar a si mesma na pilha na {-stack}
shuffle-cards-into-stack = embaralhar {$count ->
    [zero] 0 cartas na {-stack}
    [one] {$titles} na {-stack}
    *[other] {$count} cartas ({$titles}) na {-stack}
}
shuffle-stack = embaralhar {-stack}

# corp shuffling

shuffle-cards-in-server-into-rd = embaralhar todas as cartas do {$server} no {-rd}
shuffle-cards-into-rd = embaralhar {$count ->
    [zero] 0 cartas no {-rd}
    [one] {$titles} no {-rd}
    *[other] {$count} cartas ({$titles}) no {-rd}
}

# score area stuff

forfeit = abdica {$title}
add-self-to-score-area = coloca a si mesma na área de pontuação com uma agenda valendo {$value ->
    [one] 1 ponto de agenda
    *[other] {$value} pontos de agenda
}

give-bad-publicity = dar {-corp(case: "accusative")} {$count} { -bad-publicity }

# moving cards

add-self-to-grip = coloca a si mesma na {-grip}
add-card-to-grip = coloca {$title} na {-grip}
add-card-to-hq = coloca {$card-str} na {-hq}

add-card-from-stack-to-grip = move {$card-str} da {-stack} para {-grip}
add-card-to-top-of-stack = move {$card-str} para o topo da {-stack}
add-card-to-bottom-of-stack = move {$card-str} para o fundo da {-stack}

add-card-to-top-of-rd = move {$title} para o topo do {-rd}
add-card-to-bottom-of-rd = move {$title} para o fundo do {-rd}

add-cards-from-heap-to-grip = move {$titles} da {-heap} para {-grip}

move-seen-unseen-into-grip = move {$seen} e {$unseen-cnt ->
    [one] 1 carta oculta para {-grip}
    *[other] {$unseen-cnt} cartas ocultas para {-grip}
}
move-seen-into-grip = move {$seen} para {-grip}
move-unseen-into-grip = move {$unseen-cnt ->
    [one] 1 carta oculta para {-grip}
    *[other] {$unseen-cnt} cartas ocultas para {-grip}
}

move-seen-unseen-into-hq = move {$seen} e {$unseen-cnt ->
    [one] 1 carta oculta para {-hq}
    *[other] {$unseen-cnt} cartas ocultas para {-hq}
}
move-seen-into-hq = move {$seen} para {-hq}
move-unseen-into-hq = move {$unseen-cnt ->
    [one] 1 carta oculta para {-hq}
    *[other] {$unseen-cnt} cartas ocultas para {-hq}
}

# remove from the game (rfg)

rfg-card = remover {$title} do jogo

# reveal

expose-card = expor {$title}
reveal-n-cards-in-hq = revelar {$count ->
    [one] 1 carta do {-hq}
    *[other] {$count} cartas do {-hq}
}
reveal-cards-in-hq = revelar {$count ->
    [one] {$titles} do {-hq}
    *[other] {$count} cartas ({$titles}) do {-hq}
}
reveal-cards-in-grip = revelar {$count ->
    [one] {$titles} do {-grip}
    *[other] {$count} cartas ({$titles}) do {-grip}
}
reveal-top-of-stack = revelar {$title} do topo da {-stack}

disable-corp-id = desativar identidade {-corp(case:"nominative")}
disable-runner-id = desativar identidade {-runner(case:"nominative")}

# turns

take-additional-turn = ter um turno adicional depois deste
reduce-corp-max-hand-size-bad-publicity = reduzir o tamanho máximo da mão {-corp(case:"possessive")} em 1 para cada {-bad-publicity}
reduce-corp-click-next-turn = dar {-corp(case:"nominative")} {$count} {-click} a menos para gastar no próximo turno [corp-pronoun]

# rearrange stuff

rearrange-installed-ice = reorganizar qualquer ice protegendo todos os servidores
rearrange-top-n-cards-rd = reorganizar {$count ->
    [one] a primeira 1 carta do {-rd}
    *[other] as primeiras {$count} cartas do {-rd}
}
trash-or-rearrange-top-of-stack = olhar e excluir ou reorganizar {$count ->
    [one] a primeira 1 carta da {-stack}
    *[other] as primeiras {$count} cartas da {-stack}
}

swap-two-ice-positions = trocar as posições de {$card-str} w {$card-str2}

# advancement counters

advance = avançar {$card-str}
place-n-advancement-counters = colocar {$count ->
    [zero] 0 marcadores de avanço em {$card-str}
    [one] 1 marcador de avanço em {$card-str}
    *[other] {$count} marcadores de avanço em {$card-str}
}

remove-advancement-counters = remover {$count ->
    [zero] 0 marcadores de avanço em {$card-str}
    [one] 1 marcador de avanço em {$card-str}
    *[other] {$count} marcadores de avanço em {$card-str}
}

place-virus-counters = colocar {$count ->
    [one] 1 marcadore de vírus em {$title}
    *[other] {$count} marcadores de vírus em {$title}
}

purge-virus-counters = expurgar todos os marcadores de vírus

charge-card = carregar {$card-str} {$count ->
    [one] 1 vezes
    *[other] {$count} vezes
}

place-credits-on-self = colocar {$credits} {-credit} em si mesma
place-credits-on-self-for-trash-costs = colocar {$credits} {-credit} para pagar por custos de exclusão

look-at-top-cards-add-to-grip = olhar {$top-count ->
    [one] a primeira carta da pilha e mover {$add-count} para a mão
    *[other] as primeiras {$top-count} cartas da pilha e mover {$add-count} delas para a mão
}

guess = adivinhar {$choice}

reveal-copies-of-self = revelar {$count ->
    [one] 1 cópia de si mesma
    *[other] {$count} cópias de si mesma
}

# forcing

force-take-bad-publicity = forçar {-corp(case: "nominative")} a receber {$count} {-bad-publicity}
force-trash-installed-ice = forçar {-corp(case: "nominative")} a excluir um {-ice} protegendo {$server}
force-corp-trash-top-of-rd = forçar a Corp a excluir {$count ->
    [one] a primeira carta do topo do P&D
    *[other] as primeiras {$count} cartas do topo do P&D
}
force-corp-trash-additional-top-of-rd = forçar a Corp a excluir {$count ->
    [one] uma carta adicional do topo do P&D
    *[other] {$count} cartas adicionais do topo do R&D
}
force-corp-rez = forçar a Corp a acionar {$title}
force-corp-trash = forçar a Corp a excluir {$title}
force-add-all-hq-cards-to-top-of-rd = forçar {-corp(case: "nominative")} a mover todas as cartas da {-hq} para o topo do {-rd}
force-corp-pay-credits = forçar {-corp(case: "nominative")} a pagar {$credits} {-credit}
force-corp-lose-credits = forçar {-corp(case: "nominative")} a perder {$credits} {-credit}
force-corp-draw-cards = forçar {-corp(case: "nominative")} a comprar {$count ->
    [one] 1 carta
    *[other] {$count} cartas
}
force-corp-discard-from-hq = forçar {-corp(case: "nominative")} a descartar {$count ->
    [one] 1 carta do {-hq}
    *[other] {$count} cartas do {-hq}
}
force-corp-random-discard-from-hq = forçar {-corp(case: "nominative")} a descartar {$count ->
    [one] 1 carta do {-hq} aleatoriamente
    *[other] {$count} cartas do {-hq} aleatoriamente
}

force-runner-draw-cards = forçar {-runner(case: "nominative")} a comprar {$count ->
    [one] 1 carta
    *[other] {$count} cartas
}

force-runner-gain-credits = forçar {-runner(case: "nominative")} a ganhar {$credits} {-credit}

force-runner-lose-credits = forçar {-runner(case: "nominative")} a perder {$credits} {-credit}

each-player-draws-cards = obrigar cada jogador a comprar {$count ->
    [one] 1 carta
    *[other] {$count} cartas
}

# all installs

# runner installs

runner-install-card = instalar {$title}

install-with-discount = instalar {$title}, reduzindo o custo em {$discount} {-credit}
install-from-grip = instalar {$title} da {-grip}
install-from-grip-with-discount = instalar {$title} da {-grip}, reduzindo o custo em {$discount}

install-from-stack = instalar {$title} da {-stack}
install-from-stack-with-discount = instalar {$title} da {-stack}, reduzindo o custo em {$discount}
install-program-from-heap = instalar um {-program} da {-heap}
install-program-from-stack = instalar um {-program} da {-stack}

# hosting

host-self-as-condition-counter = hospedar a si mesma em {$card-str} com um marcador de condição hospedado
host-card-on-card = hospedar {$title} em {$card-str}

# rezzing

rez-card = acionar {$card-str}
derez-card = suspender {$card-str}
derez-cards = suspender {$card-strs}

# make a run

make-a-run = fazer um corre
make-a-run-on = fazer um corre no {$server}
target-server = mirar em {$server}
target-no-server = não escolher nenhuma servidor
make-a-run-on-preventing-all-damage = fazer um corre no {$server}, evitando todo dano
run-on-with-no-rezzed-ice = fazer um corre no {$server}, no qual nenhum gelo pode ser acionado
rfg-to-make-a-run-on = remover {$title} do jogo para fazer um corre no {$server}

# redirect run

redirect-run-to-archives = mude o servidor atacado para {-archives}
redirect-run-to-hq = mude o servidor atacado para {-hq}
redirect-run-to-rd = mude o servidor atacado para {-rd}

# end run

end-run = encerrar o corre

# icebreaker strength

give-strength-to-icebreaker-during-run = dar +{$bonus} de força para {$title} durante o corre
give-strength-to-icebreaker-remainder-of-run = dar +{$bonus} de força para {$card-str} durante o corre
give-strength-all-icebreakers-during-run = dar +{$bonus} de força para todos os quebra-gelos durante o corre

# ice

ice-gains-barrier-code-gate-sentry-end-of-turn = {$card-str} ganha barreira, portão codificado e sentinela até o fim do turno

bypass-ice = ultrapassar {$card-str}

prevent-run-ending = evitar que o corre seja encerrado
prevent-ice-rezzed-during-run = evitar que {-ice-type} seja acionado durante o corre
prevent-corp-rez-card-during-turn = evitar que {-corp(case:"nominative")} acione {$card-str} até o fim do turno
prevent-corp-rez-non-ice-on-runner-turn = evitar que {-corp(case:"nominative")} acione cartas não-gelo durante o turno {-runner(case:"possessive")}

increase-rez-cost-first-unrezzed-approached-ice = aumentar o custo para acionar o primeiro {-ice} gelo não-acionado em {$credits} {-credit}

# prevention

prevent-core-damage = evitar {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}
prevent-meat-damage = evitar {$count ->
    [one] 1 dano físico
    *[other] {$count} danos físicos
}
prevent-net-damage = evitar {$count ->
    [one] 1 dano virtual
    *[other] {$count} danos virtuais
}

prevent-corp-advancing-cards-next-turn = evitar que {-corp(case: "nominative")} avance cartas durante o próximo turno dela

# Damage

do-meat-damage = causar {$count ->
    [one] 1 dano físico
    *[other] {$count} danos físicos
}
do-net-damage = causar {$count ->
    [one] 1 dano virtual
    *[other] {$count} danos virtuais
}
do-brain-damage = causar {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}
do-core-damage = causar {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}

suffer-meat-damage = sofrer {$count ->
    [one] 1 dano físico
    *[other] {$count} danos físicos
}
suffer-net-damage = sofrer {$count ->
    [one] 1 dano virtual
    *[other] {$count} danos virtuais
}
suffer-brain-damage = sofrer {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}
suffer-core-damage = sofrer {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}

prevent-damage-until-next-turn = evitar todo dano até o seu próximo turno

# Access

access-another-card = accessar outra carta
access-card = accessar {$card-str}
access-additional-in-hq = accessar {$count ->
    [one] 1 carta adicional no {-hq}
    *[other] {$count} cartas adicionais no {-hq}
}
access-additional-in-rd = accessar {$count ->
    [one] 1 carta adicional no {-rd}
    *[other] {$count} cartas adicionais no {-rd}
}
access-from-bottom-of-rd = accessar cartas do fundo do {-rd}

# searching

search-stack-for-connection-resource = procurar na {-stack} por um recurso de conexão
search-stack-for-run-event = procurar na {-stack} por um evento de corre
search-stack-for-virtual-resource = procurar na {-stack} por um recurso virtual

## Specific card abilities

# Apocalypse
trash-all-installed-corp = excluir todas as cartas instaladas { -corp(case: "genitive") }

# Apocalypse
turn-all-installed-runner-facedown = virar para baixo todas as cartas instaladas { -runner(case: "genitive") }

# Rebirth

change-identity = mudar identidade para {$title}

## Payments

payment-click = gasta {$value ->
    [one] {-click}
    *[other] {$value} {-click}
}
payment-credit = paga {$value} {-credit}
payment-x-credit = paga {$value} {-credit}
payment-credit-pool = paga {$value} {-credit} da sua {-credit-pool}
payment-hosted-credit = paga {$value} {-credit} de {$title}
payment-bad-publicity = paga {$value} {-credit} da {-bad-publicity}

payment-extend = exclui {$title} do {-hq}
payment-trash-can = [trash]
payment-trash-self = esclui {$title}
payment-forfeit = abdica de {$count ->
    [zero] 0 agendas
    [one] 1 agenda ({$titles})
    *[other] {$count} agendas ({$titles})
}
payment-forfeit-self = abdica de {$title}

payment-gain-tags = recebe {$count ->
    [zero] 0 marcas
    [one] 1 marca
    *[other] {$count} marcas
}
payment-tag = remove {$count ->
    [zero] 0 marcas
    [one] 1 marca
    *[other] {$count} marcas
}
payment-x-tags = remove {$count ->
    [zero] 0 marcas
    [one] 1 marca
    *[other] {$count} marcas
}
payment-gain-bad-publicity = ganha {$count} má publicidade
payment-return-to-grip = devolve {$title} para a {-grip}
payment-return-to-hq = devolve {$title} para o {-hq}

payment-remove-from-game = remove {$title} do jogo
payment-rfg-program = remove {$count ->
    [zero] 0 programs instalados do jogo
    [one] 1 programa instalado do jogo ({$titles})
    *[other] {$count} programas instaldos do jogo ({$titles})
}
payment-trash-installed = exclui {$count ->
    [zero] 0 cartas instaladas
    [one] 1 carta instalada ({$titles})
    *[other] {$count} cartas instaladas ({$titles})
}
payment-trash-other-installed = exclui {$count ->
    [zero] 0 cartas instaladas
    [one] 1 carta instalada ({$titles})
    *[other] {$count} cartas instaladas ({$titles})
}
payment-trash-hardware = exclui {$count ->
    [zero] 0 hardwares instalados
    [one] 1 hardware instalado ({$titles})
    *[other] {$count} hardware instalado ({$titles})
}
payment-trash-program = exclui {$count ->
    [zero] 0 programas instalados
    [one] 1 programa instalado ({$titles})
    *[other] {$count} programas instalados ({$titles})
}
payment-trash-resource = exclui {$count ->
    [zero] 0 recursos instalados
    [one] 1 recurso instalado ({$titles})
    *[other] {$count} recursos instalados ({$titles})
}
payment-trash-connection = exclui {$count ->
    [zero] 0 recursos de conexão instalados
    [one] 1 recurso de conexão instalado ({$titles})
    *[other] {$count} recursos de conexão instalados ({$titles})
}
payment-trash-ice = exclui {$count ->
    [zero] 0 {-ice-type} instalados e acionados
    [one] 1 {-ice-type} instalado e acionado ({$titles})
    *[other] {$count} {-ice-type} instalados e acionados ({$titles})
}
payment-trash-bioroid = exclui {$count ->
    [zero] 0 Bioroids instalados e acionados
    [one] 1 Bioroid instalado e acionado ({$titles})
    *[other] {$count} Bioroids instalados e acionados ({$titles})
}

payment-trash-from-stack = exclui {$count ->
    [zero] 0 cartas do topo da {-stack}
    [one] 1 carta do topo da {-stack}
    *[other] {$count} cartas do topo da {-stack}
}
payment-trash-from-rd = exclui {$count ->
    [zero] 0 cartas do topo do {-rd}
    [one] 1 carta do topo do {-rd}
    *[other] {$count} cartas do topo do {-rd}
}
payment-trash-from-grip = exclui {$count ->
    [zero] 0 cartas da {-grip}
    [one] 1 carta ({$titles}) da {-grip}
    *[other] {$count} cartas ({$titles}) da {-grip}
}
payment-trash-from-hq = exclui {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta do {-hq}
    *[other] {$count} cartas do {-hq}
}
payment-reveal-trash-from-grip = reveals and trashes {$count ->
    [zero] 0 cartas da {-grip}
    [one] 1 carta ({$titles}) da {-grip}
    *[other] {$count} cartas ({$titles}) da {-grip}
}
payment-reveal-trash-from-hq = revela e exclui {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta ({$titles}) do {-hq}
    *[other] {$count} cartas ({$titles}) do {-hq}
}
payment-randomly-trash-from-grip = exclui aleatoriamente {$count ->
    [zero] 0 cartas da {-grip}
    [one] 1 carta ({$titles}) da {-grip}
    *[other] {$count} cartas ({$titles}) da {-grip}
}
payment-randomly-trash-from-hq = exclui aleatoriamente {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta do {-hq}
    *[other] {$count} cartas do {-hq}
}
payment-randomly-reveal-trash-from-grip = revela e exclui {$count ->
    [zero] 0 cartas da {-grip}
    [one] 1 carta aleatoriamente ({$titles}) da {-grip}
    *[other] {$count} cartas aleatoriamente ({$titles}) da {-grip}
}
payment-randomly-reveal-trash-from-hq = revela e exclui {$count ->
    [zero] 0 cartas do {-hq}
    [one] 1 carta aleatoriamente ({$titles}) do {-hq}
    *[other] {$count} cartas aleatoriamente ({$titles}) do {-hq}
}
payment-trash-all-cards-in-hq = exclui todas as cartas ({$count} total) no {-hq}
payment-trash-all-cards-in-grip = exclui todas as cartas ({$count} total) na {-grip} ({$titles})

payment-trash-hardware-in-grip = exclui {$count ->
    [one] 1 hardware da {-grip} ({$titles})
    *[other] {$count} hardwares da {-grip} ({$titles})
}
payment-trash-program-in-grip = exclui {$count ->
    [one] 1 programas da {-grip} ({$titles})
    *[other] {$count} programas da {-grip} ({$titles})
}
payment-trash-resource-in-grip = exclui {$count ->
    [one] 1 recurso da {-grip} ({$titles})
    *[other] {$count} recursos da {-grip} ({$titles})
}

payment-meat = sofrer {$count ->
    [one] 1 dano físico
    *[other] {$count} danos físicos
}
payment-net = sofrer {$count ->
    [one] 1 dano virtual
    *[other] {$count} danos virtuais
}
payment-core = sofrer {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}

payment-shuffle-installed-into-stack = embaralha {$count ->
    [one] 1 carta ({$titles}) na {-stack}
    *[other] {$count} cartas ({$titles}) na {-stack}
}
payment-shuffle-installed-into-rd = embaralha {$count ->
    [one] 1 carta no {-rd}
    *[other] {$count} cartas no {-rd}
}
payment-add-installed-bottom-stack = move {$count ->
    [one] 1 carta instalada ({$titles}) para o fundo da {-stack}
    *[other] {$count} cartas instaladas ({$titles}) para o fundo da {-stack}
}
payment-add-installed-bottom-rd = move {$count ->
    [one] 1 carta instalada ({$titles}) para o fundo do {-rd}
    *[other] {$count} cartas instaladas ({$titles}) para o fundo do {-rd}
}

payment-turn-hosted-matryoshka-facedown = vira para baixo {$count ->
    [one] 1 cópia hospedada de Matryoshka
    *[other] {$count} cópias hospedadas de Matryoshka
}

payment-add-random-from-hand-to-bottom-of-stack = move {$count ->
    [one] 1 carta aleatória para o fundo da {-stack}
    *[other] {$count} cartas aleatórias para o fundo da {-stack}
}
payment-add-random-from-hand-to-bottom-of-rd = move {$count ->
    [one] 1 carta aleatória para o fundo do {-rd}
    *[other] {$count} cartas aleatórias para o fundo do {-rd}
}

payment-hosted-to-hq = move {$count ->
    [one] 1 carta hospedada para {-hq} ({$titles})
    *[other] {$count} cartas hospedadas para {-hq} ({$titles})
}

payment-advancement-counter = gasta {$count ->
    [one] 1 marcador de avanço hospedado em {$title}
    *[one] {$count} marcadores de avanço hospedadoss em {$title}
}
payment-agenda-counter = gasta {$count ->
    [one] 1 marcador de agenda hospedado em {$title}
    *[one] {$count} marcadores de agenda hospedados em {$title}
}
payment-power-counter = gasta {$count ->
    [one] 1 marcador de energia hospedado em {$title}
    *[one] {$count} marcador de energia hospedados em {$title}
}
payment-virus-counter = gasta {$count ->
    [one] 1 marcador de vírus hospedado em {$title}
    *[one] {$count} marcadores de vírus hospedados em {$title}
}
payment-any-agenda-counter = gasta {$count ->
    [one] 1 marcador de agenda hospedado em {$title}
    *[other] {$count} marcadores de agenda hospedados em {$title}
}
payment-any-virus-counter = gasta {$count ->
    [one] 1 marcador de vírus hospedado em {$title}
    *[other] {$count} marcadores de vírus hospedados em {$title}
}

payment-derez-harmonic = suspende {$count} {-ice-type} Harmônico ({$titles})

## game.core.to-string/card-str

# it's one thing to say "uses Corroder", it's another to say "this specific Ice
# Wall on the table".

# "Argus"
card-str-identity = {$title}

# "Corroder"
card-str-runner-seen = {$title}

# "installed Corroder"
card-str-runner-installed-seen = um {$title} instalado

# "a card in the grip"
card-str-runner-grip = uma carta na {-grip}

# "Corroder in the heap"
card-str-runner-discard = {$title} na {-heap}

# "a facedown card"
card-str-runner-unknown = uma carta virada para baixa

# "hosted Corroder"
card-str-runner-hosted-seen = {$title} hospedado

# "hosted facedown card"
card-str-runner-hosted-unknown = carta hospedada virada para baixo

# "Merger in the Runner's score area"
card-str-runner-scored = {$title} na área de pontuação {-runner(case: "possessive")}

# "Merger in the Corp's score area"
card-str-corp-scored = {$title} na área de pontuação {-corp(case: "possessive")}
card-str-corp-rfg = {$title} removido do jogo
card-str-corp-play-area = {$title} na área de jogo {-corp(case: "possessive")}
card-str-corp-destroyed = destruiu {$title}

# "hosted Ice Wall"
card-str-corp-hosted-seen = hospedou {$title}
card-str-corp-hosted-known = hospedou {$title} virado para baixo
card-str-corp-hosted-unknown = hospedou carta {$server ->
    [archives] na raiz do {-archives}
    [hq] na raiz do {-hq}
    [rd] na raiz do {-rd}
    *[other] no servidor {$server-n}
}

# "NGO Front in Server 5"
card-str-corp-installed-remote-seen = {$title} no Servidor {$server-n}

# "facedown Obokata Protocol in Server 2"
card-str-corp-installed-remote-known = {$title} virado para baixo no Servidor {$server-n}

# "a card in Server 1"
card-str-corp-installed-remote-unknown = uma carta no Servidor {$server-n}

# "Prisec in root of HQ"
card-str-corp-installed-central-seen = {$server ->
    [archives] {$title} na raiz do {-archives}
    [hq] {$title} na raiz do {-hq}
    [rd] {$title} na raiz do {-rd}
    *[other] central desconhecido ({$server})
}

# "facedown Ryon Knight in root of R&D"
card-str-corp-installed-central-known = {$title} virado para baixo na raiz de {$server ->
    [archives] {-archives}
    [hq] {-hq}
    [rd] {-rd}
    *[other] central desconhecido ({$server})
}

# "a card in root of Archives"
card-str-corp-installed-central-unknown = uma carta na raiz de {$server ->
    [archives] {-archives}
    [hq] {-hq}
    [rd] {-rd}
    *[other] central desconhecido ({$server})
}

# "Ice Wall protecting HQ at position 1"
card-str-corp-installed-ice-seen = {$title} protegendo {$server ->
    [archives] {-archives} na posição {$position}
    [hq] {-hq} na posição {$position}
    [rd] {-rd} na posição {$position}
    *[other] Servidor {$server-n} na posição {$position}
}

# "facedown ICE protecting HQ at position 1"
card-str-corp-installed-ice-known = {$title} virado para baixo protegendo {$server ->
    [archives] {-archives} na posição {$position}
    [hq] {-hq} na posição {$position}
    [rd] {-rd} na posição {$position}
    *[other] Servidor {$server-n} na posição {$position}
}

# "ICE protecting HQ at position 1"
card-str-corp-installed-ice-unknown = {-ice-type} protegendo {$server ->
    [archives] {-archives} na posição {$position}
    [hq] {-hq} na posição {$position}
    [rd] {-rd} na posição {$position}
    *[other] Servidor {$server-n} na posição {$position}
}

### Standalone Messages

## Game End

msg_tie = A partida terminou em empate.
msg_win = {$username} venceu a partida.
msg_concede = {$username} concedeu a partida.
msg_win-decked = {$username} esvaziou o baralho.
msg_win-flatline = {$username} foi exterminado.
msg_clear-win = {$username} atingiu a condição de vitória.

## Mulligan

msg_mulligan-take = {$username} fez o mulligan.
msg_mulligan-keep = {$username} mantém sua mão.

## Moving

msg_draw-cards = {$username} compra {$count ->
    [zero] 0 cartas.
    [one] 1 carta.
    *[other] {$count} cartas.
}

msg_forfeit-agenda = {$username} abdica de {$title}.

msg_trash-card = {$username} exclui {$card-str}.

msg_trash-cards = {$username} exclui {$count ->
    [zero] 0 cartas.
    [one] 1 carta ({$titles}).
    *[other] {$count} cartas ({$titles}).
}

msg_derez-card = {$username} suspende {$card-str}.
msg_derez-cards = {$username} suspende {$card-strs}.

msg_rfg-n-cards-from-stack = {$username} remove {$count ->
    [one] a primeira carta do topo da {-stack} do jogo.
    *[other] as primeiras {$count} cartas do topo da {-stack} do jogo.
}

## Runs

# TODO payment may be empty, not sure what conditional is correct to check that. needed for make/makes wording choice
msg_make-a-run-on = {$username} {$payment} para fazer um corre no {$server}.
msg_make-a-run-on-ignoring-costs = {$username} {$payment} para fazer um corre no {$server}, ignorando todos os custos.
msg_bypass-ice = {$username} ultrapassa {$title}.
msg_approach-ice = {$username} se aproxima de {$card-str}.
msg_encounter-ice = {$username} encontra {$card-str}.
msg_pass-ice = {$username} passa {$card-str}.
msg_continue = {$username} continuará o corre.
msg_jack-out = {$username} desconecta.
msg_approach-server = {$username} se aproxima do {$server}.
msg_breach-server = {$username} viola o {$server}.

## Accesses

msg_access-card = {$username} accessa {$title} do {$server}.
msg_access-card-unseen = {$username} accessa uma carta oculta do {$server}.
msg_pay-access-card = {$username} {$payment} para accessar {$title} do {$server}.
msg_pay-access-card-unseen = {$username} {$payment} para accessar uma carta oculta do {$server}.
msg_access-archives = {$username} accessa todo o resto no {-archives}.
msg_steal-agenda = {$username} rouba {$title} e ganha {$value ->
    [one] 1 ponto de agenda.
    *[other] {$value} pontos de agenda.
}

## Scoring

msg_advance = {$username} {$payment} para avançar {$card-str}.
msg_score-agenda = {$username} pontua {$title} e ganha {$value ->
    [one] 1 ponto de agenda.
    *[other] {$value} pontos de agenda.
}
msg_pay-score-agenda = {$username} {$payment} para pontuar {$title}.

## Damage

msg_trash-damage = {$username} exclui {$titles} devido a {$damage}.

## Traces

msg_increase-trace-strength = {$username} {$payment} para aumentar a força de rastreio para {$value}.

## Turn messages

msg_corp-start-of-turn = {$username} começou seu turno {$turn} com {$credits} {-credit} e {$cards ->
    [one] 1 carta no { -hq }.
    *[other] {$cards} cartas no { -hq }.
}
msg_corp-end-of-turn = {$username} encerra seu turno {$turn} com {$credits} {-credit} e {$cards ->
    [one] 1 carta no { -hq }.
    *[other] {$cards} cartas no { -hq }.
}

msg_runner-start-of-turn = {$username} começou seu turno {$turn} com {$credits} {-credit} e {$cards ->
    [one] 1 carta na { -grip }.
    *[other] {$cards} cartas na { -grip }.
}
msg_runner-end-of-turn = {$username} encerra seu turno {$turn} com {$credits} {-credit} e {$cards ->
    [one] 1 carta na { -grip }.
    *[other] {$cards} cartas na { -grip }.
}

msg_mandatory-start-of-turn-draw = {$username} faz a compra obrigatória do começo do seu turno.

msg_no-further-actions = {$username} não tem mais nenhuma ação.

msg_skip-discard-step = {$username} pula sua fase de descarte neste turno.

msg_corp-discard-cards-from-hand-eot = {$username} descarta {$cards ->
    [one] 1 carta do { -hq } no fim do turno.
    *[other] {$cards} cartas do { -hq } no fim do turno.
}
msg_runner-discard-cards-from-hand-eot = {$username} descarta {$cards} cartas da {-stack} no fim do turno.

msg_extra-turns-remaining = {$username} terá {$turns ->
    [one] 1 turno extra sobrando.
    *[other] {$turns} turnos extras sobrando.
}

## Waiting Prompts

waiting-corp-default = Aguardando {-corp(case: "nominative")} tomar uma decisão.
waiting-runner-default = Aguardando {-runner(case: "nominative")} tomar uma decisão.
waiting-trash-prevention-triggers = Aguardando oponente resolver os gatilhos de prevenção de exclusão.
waiting-pre-damage-triggers = Aguardando oponente resolver gatilhos pré-dano.
waiting-damage-triggers = Aguardando oponente resolver gatilhos de dano..
waiting-prevent-when-encountered = Aguardando oponente evitar uma habilidade de "quando encontrado".
waiting-prevent-run-ending = Aguardando oponente evitar encerramento do corre.
waiting-prevent-jacking-out = Aguardando oponente evitar que você desconecte.
waiting-prevent-expose = Aguardando oponente evitar uma exposição.
waiting-prevent-bad-publicity = Aguardando oponente evitar {-bad-publicity}.
waiting-prevent-tags = Aguardando oponente evitar marcas.

## Prompts

prompt_access-additional-card = Accessar 1 carta adicional?

prompt_choose-a-card = Escolha uma carta

prompt_choose-a-card-in-archives = Escolha uma carta no {-archives}

prompt_choose-a-card-in-grip = Escolha uma carta na {-grip}

prompt_choose-a-card-in-heap = Escolha uma carta na {-heap}

prompt_choose-a-card-in-hq = Escolha uma carta no {-hq}

prompt_choose-a-card-in-hq-to-add-to-the-bottom-of-rd = Escolha uma carta no {-hq} para mover para o fundo do {-rd}

prompt_choose-a-card-in-hq-to-add-to-the-top-of-rd = Escolha uma carta no {-hq} para mover para o fundo do {-rd}

prompt_choose-a-card-in-hq-to-install = Escolha uma carta no {-hq} para instalar

prompt_choose-a-card-in-hq-to-trash = Escolha uma carta no {-hq} para excluir

prompt_choose-a-card-in-this-server = Escolha uma carta neste servidor

prompt_choose-a-card-that-can-be-advanced = Escolha uma carta que pode ser avançada

prompt_choose-a-card-that-can-be-advanced-to-place-advancement-counter-on = Escolha uma carta que pode ser avançada para colocar 1 marcador de avanço

prompt_choose-a-card-to-access = Escolha uma carta para acessar

prompt_choose-a-card-to-access-you-must-access-all-cards = Escolha uma carta para acessar. Você tem que acessar todas as cartas

prompt_choose-a-card-to-add-to-grip = Escolha uma carta para mover para a {-grip}

prompt_choose-a-card-to-add-to-hq = Escolha uma carta para mover para o {-hq}

prompt_choose-a-card-to-add-to-the-bottom-of-stack = Escolha uma carta para mover para o fundo da {-stack}

prompt_choose-a-card-to-add-to-the-top-of-rd = Escolha uma carta para mover para o topo do {-rd}

prompt_choose-a-card-to-derez = Escolha uma carta para suspender

prompt_choose-a-card-to-install = Escolha uma carta para instalar

prompt_choose-a-card-to-install-facedown = Escolha uma carta para instalar virada para baixo

prompt_choose-a-card-to-install-from-archives = Escolha uma carta do {-archives} para instalar

prompt_choose-a-card-to-install-from-hq = Escolha uma carta do {-hq} para instalar

prompt_choose-a-card-to-move-next-onto-rd = Escolha a próxima carta para mover para {-rd}

prompt_choose-a-card-to-trash = Escolha uma carta para excluir

prompt_choose-a-card-type = Escolha um tipo de carta

prompt_choose-a-faceup-card = Escolha uma carta virada para cima

prompt_choose-a-hosted-card = Escolha uma carta hospedada

prompt_choose-a-location-to-install = Escolha uma locação para instalar {$title}

prompt_choose-a-piece-of-hardware = Escolha um hardware

prompt_choose-a-piece-of-hardware-to-trash = Escolha um hardware para excluir

prompt_choose-a-piece-of-ice = Escolha um gelo

prompt_choose-a-piece-of-ice-protecting-this-server = Escolha um gelo protegendo este servidor

prompt_choose-a-piece-of-ice-to-install = Escolha um gelo para instalar

prompt_choose-a-piece-of-ice-to-install-from-hq = Escolha um gelo para instalar do {-hq}

prompt_choose-a-piece-of-ice-to-place-advancement-counter-on = Escolha um gelo para colocar 1 marcador de avanço

prompt_choose-a-piece-of-ice-to-trash = Escolha um gelo para excluir

prompt_choose-a-program-or-piece-of-hardware-to-install = Escolha um hardware para instalar

prompt_choose-a-program-to-host = Escolha um programa para hospedar

prompt_choose-a-program-to-install = Escolha um programa para instalar

prompt_choose-a-program-to-trash = Escolha um programa para excluir

prompt_choose-a-remote-server = Escolha um servidor remoto

prompt_choose-a-remote-server-to-run = Escolha um servidor remoto para o corre

prompt_choose-a-resource-to-trash = Escolha um recurso para excluir

prompt_choose-a-server = Escolha um servidor

prompt_choose-a-server-to-install-on = Escolha um servidor para instalar {$title}

prompt_choose-a-subroutine-to-resolve = Escolha uma sub-rotina para resolver

prompt_choose-a-trigger-to-resolve = Escolha um gatilho para resolver

prompt_choose-an-ability-to-resolve = Escolha uma habilidade para resolver

prompt_choose-an-ability-to-resolve-remaining = Escolha uma habilidade para resolver ({$count} restantes)

prompt_choose-an-agenda = Escolha uma agenda

prompt_choose-an-agenda-to-add-to-the-bottom-of-rd = Escolha uma agenda para mover para o fundo do {-rd}

prompt_choose-an-agenda-to-forfeit = Escolha uma agenda para abdicar

prompt_choose-an-event-to-play = Escolha um evento para jogar

prompt_choose-an-ice-subtype = Escolha um sub-tipo de gelo

prompt_choose-an-icebreaker = Escolha um quebra-gelo

prompt_choose-an-iced-server = Escolha um servidor com gelo

prompt_choose-an-installed-card = Escolha uma carta instalada

prompt_choose-an-installed-card-to-place-advancement-counters-on-remaining = Escolha uma carta instalada para colocar marcadores de avanço ({$count} restantes)

prompt_choose-an-installed-card-to-trash = Escolha uma carta instalada para excluir

prompt_choose-another-server-and-redirect-the-run = Escolha um outro servidor e redirecione o corre para sua posição mais externa

prompt_choose-any-number-of-cards-in-hq-to-trash = Escolha um número qualquer de cartas no {-hq} para excluir

prompt_choose-any-number-of-rezzed-cards-to-trash = Escolha um número qualquer de cartas acionadas para excluir

prompt_choose-installed-card-to-trash = Escolha {$count ->
    [one] {$count} carta instalada
    *[other] {$count} cartas instaladas
} para excluir

prompt_choose-installed-runner-cards = Escolha {$count ->
    [one] uma carta {-runner(case: "genitive")} instalada
    *[other] {$count} cartas {-runner(case: "genitive")} instaladas
}

prompt_choose-one = Escolha um

prompt_choose-one-choice-of = Escolha um. Escolha {$current} de {$total}

prompt_choose-one-remaining = Escolha um ({$count} restantes)

prompt_choose-pieces-of-ice-to-swap = Escolha 2 gelos para trocar

prompt_choose-target = Escolha um alvo para {$title}

prompt_choose-targets-at-least = Escolha pelo menos {$count ->
    [one] {$count} alvo para {$title}
    *[other] {$count} alvos para {$title}
}

prompt_choose-targets-between = Escolha no mínimo {$min} e no máximo {$max} alvos para {$title}

prompt_choose-targets-exactly = Escolha {$count ->
    [one] {$count} alvo para {$title}
    *[other] {$count} alvos para {$title}
}

prompt_choose-targets-up-to = Escolha até {$count ->
    [one] {$count} alvo para {$title}
    *[other] {$count} alvos para {$title}
}

prompt_choose-up-to-cards-in-hq-to-trash = Escolha até {$count} {$count ->
    [one] carta
    *[other] cartas
} no {-hq} para excluir

prompt_do-core-damage = Causar {$count} {$count ->
    [one] dano letal
    *[other] danos letais
}?

prompt_do-meat-damage = Causar {$count} {$count ->
    [one] dano físico
    *[other] danos físicos
}?

prompt_draw-cards = Comprar {$count ->
    [one] {$count} carta?
    *[other] {$count} cartas?
}

prompt_gain-click = Ganhar [Click]?

prompt_gain-credits = Ganhar {$credits} [Credits]?

prompt_give-the-runner-tag = Dar {-runner(case: "accusative")} 1 marca?

prompt_how-many-advancement-counters-do-you-want-to-move = Quantos marcadores de avanço você quer mover?

prompt_how-many-advancement-counters-do-you-want-to-place = Quantos marcadores de avanço você quer colocar?

prompt_how-many-cards-do-you-want-to-draw = Quantas cartas você quer comprar?

prompt_how-many-copies-do-you-want-to-reveal = Quantas cópias de {$title} você quer revelar?

prompt_how-many-credits-do-you-want-to-move = Quantos créditos você quer mover?

prompt_how-many-credits-do-you-want-to-pay = Quantos créditos você quer pagar?

prompt_how-many-credits-do-you-want-to-spend = Quantos créditos você quer gastar?

prompt_how-many-credits-do-you-want-to-store = Quantos créditos você quer armazenar?

prompt_how-many-hosted-credits-do-you-want-to-take = Quantos créditos hospedados você quer pegar?

prompt_how-many-power-counters-do-you-want-to-place = Quantos marcadores de energika você quer colocar?

prompt_install = Instalar {$title}?

prompt_install-a-program = Instalar um programa?

prompt_install-another-copy = Instalar outra cópia de {$title}?

prompt_let-the-runner-gain-credits = Deixar {-runner(case: "accusative")} ganhar 2 [Credits]?

prompt_look-at-the-top-cards-of-rd = Olhe {$count ->
    [one] a primeira carta do topo do {-rd}?
    *[other] as primeiras {$count} cartas do topo do {-rd}?
}

prompt_make-another-run-on-rd = Fazer outro corre no {-rd}?

prompt_move-to-the-bottom-of-rd = Mover {$title} para o fundo do {-rd}?

prompt_move-where = Mover {$title} para onde?

prompt_name-a-runner-card = Nomeie uma carta {-runner(case: "genitive")}

prompt_pay-credits-to-access-additional-card = Pagar {$credits} [Credits] para acessar 1 carta adicional?

prompt_pay-credits-to-gain-click = Pagar {$credits} [Credits] para ganhar [Click]?

prompt_pay-credits-to-use-ability = Pagar {$credits} [Credits] para usar a habilidade de {$title}?

prompt_place-power-counter-on = Colocar 1 marcador de energia em {$title}?

prompt_place-virus-counter = Colocar 1 marcador de vírus?

prompt_place-virus-counter-on = Colocar 1 marcador de vírus em {$title}?

prompt_purge-virus-counters = Expurgar contadores de vírus?

prompt_remove-how-many-tags = Remover quantas marcas?

prompt_search-for-a-card = Procurar por uma carta?

prompt_search-rd-for-a-piece-of-ice = Procurar no {-rd} por um gelo?

prompt_search-rd-for-ice-to-install-protecting-a-remote-server = Procurar {-rd} por um gelo para instalar e proteger um servidor remoto?

prompt_shuffle-a-copy-back-into-stack = Embaralhar de volta para a {-stack} uma cópia de {$title}?

prompt_spend-hosted-power-counter-to-access-additional-card = Gastar 1 marcador de energia hospedado para acessar 1 carta adicional?

prompt_swap-pieces-of-ice = Trocar 2 gelos?

prompt_swap-with-another-ice = Trocar {$card} com outro gelo?

prompt_take-bad-publicity = Receber {$count} {-bad-publicity}?

prompt_the-top-card-of-rd-is = A carta do topo do {-rd} é {$title}

prompt_the-top-card-of-the-stack-is = A carta do topo da {-stack} é {$title}

prompt_top-cards-of-rd = {$count ->
    [one] A carta do topo do {-rd} é {$titles}
    *[other] As cartas do topo do {-rd} são (topo->fundo): {$titles}
}

prompt_top-cards-of-stack = {$count ->
    [one] A carta do topo da {-stack} é {$titles}
    *[other] As cartas do topo da {-stack} são (topo->fundo): {$titles}
}

prompt_trash = Excluir {$title}?

prompt_trash-to-force-the-corp-to-trace = Excluir {$title} para forçar {-corp(case: "accusative")} para rastrear

prompt_trash-to-reduce-the-base-trace-strength = Excluir {$title} para reduzir a força inicial do rastreio para 0?

prompt_which-position-to-install-in = Instalar em qual posição?(0 é a mais interna)

prompt_you-have-no-ice-in-rd = Você não tem nenhum gelo no {-rd}

## Prompt Choices

choice_add-to-score-area = Mover {$title} para área de pontuação

choice_bottom-of-rd = Fundo do {-rd}

choice_bottom-of-stack = Fundo da {-stack}

choice_cancel = Cancelar

choice_card-from-deck = Carta do baralho

choice_card-from-hand = Carta da mão

choice_carry-on = Prossiga!

choice_done = Concluído

choice_draw-cards = Comprar {$count ->
    [one] {$count} carta
    *[other] {$count} cartas
}

choice_end-the-run = Encerrar o corre

choice_everything-else = Todo o resto

choice_facedown-card-in-archives = Carta virada para baixo no {-archives}

choice_gain-credits = Ganhar {$credits} [Credits]

choice_gain-credits-and-draw-cards = Ganhar {$credits} [Credits] e comprar {$count ->
    [one] {$count} carta
    *[other] {$count} cartas
}

choice_i-want-to-start-over = Eu quero recomeçar do início

choice_install = Instalar {$title}

choice_jack-out = Desconectar

choice_no = Não

choice_no-action = Nenhuma ação

choice_no-server = Nenhum servidor

choice_none = Nada

choice_ok = OK

choice_pass-priority = Passar prioridade

choice_pay-credits = Pagar {$credits} [Credits]

choice_pay-to-access = Pagar para acessar

choice_pay-to-steal = Pagar para roubar

choice_pay-to-trash = Pagar {$count} [Credits] para excluir

choice_remove-tags = {$count ->
    [one] Remover 1 marca
    *[other] Remover {$count} marcas
}

choice_roll-d6 = Rolar um d6

choice_spend-click = gastar [Click]

choice_start-over = Começar de novo

choice_steal = Roubar

choice_suffer-core-damage = Sofrer {$count ->
    [one] 1 dano letal
    *[other] {$count} danos letais
}

choice_suffer-meat-damage = Sofrer {$count ->
    [one] 1 dano físico
    *[other] {$count} danos físicos
}

choice_suffer-net-damage = Sofrer {$count ->
    [one] 1 dano virtual
    *[other] {$count} danos virtuais
}

choice_take-tags = Receber {$count ->
    [one] {$count} marca
    *[other] {$count} marcas
}

choice_the-corp-trashes-a-program = A Corp exclui um programa

choice_top-of-rd = Topo do {-rd}

choice_top-of-stack = Topo da {-stack}

choice_trash = Excluir {$card}

choice_trash-an-installed-card = Excluir uma carta instalada

choice_unrezzed-upgrade = Upgrade não-acionado

choice_yes = Sim
