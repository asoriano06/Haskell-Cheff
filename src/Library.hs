module Library where
import PdePreludat

data Participante=Participante{
    nombre::String,
    trucosDeCocina::[Plato->Plato],
    especialidad::Plato
}

data Plato=Plato{
    dificultad::Number,
    componentes::[Componente]
}

data Componente=Componente{
    nombreIngrediente::String,
    peso::Number
}

--- Aux para las funciones pedidas

condimentar::String->Number->Plato->Plato
condimentar unIngrediente pesoIngrediente unPlato
    |tieneIngrediente unPlato unIngrediente = unPlato{componentes = map(aniadirPesoSiEstaelComponente unIngrediente pesoIngrediente)(componentes unPlato)}
    |otherwise = aniadirIngrediente (Componente unIngrediente pesoIngrediente) unPlato

tieneIngrediente::Plato->String->Bool
tieneIngrediente unPlato unIngrediente = any (==unIngrediente) (map nombreIngrediente (componentes unPlato))

aniadirPesoSiEstaelComponente::String->Number->Componente->Componente
aniadirPesoSiEstaelComponente unIngrediente pesoIngrediente unComponente
    |(==unIngrediente).nombreIngrediente$unComponente = modificarPeso (+pesoIngrediente) unComponente
    |otherwise = unComponente

modificarPeso::(Number->Number)->Componente->Componente
modificarPeso modificacion unComponente = unComponente{peso = max 0 . modificacion . peso $ unComponente}

aniadirIngrediente::Componente->Plato->Plato
aniadirIngrediente unComponente unPlato = unPlato{componentes= unComponente : (componentes unPlato)}

sinComponentesMenores::[Componente]->[Componente]
sinComponentesMenores unosComponentes = filter (noEsComponenteMenor) unosComponentes

noEsComponenteMenor::Componente->Bool
noEsComponenteMenor unComponente = (>=10) . peso $ unComponente

salado::Componente->Bool
salado unComponente = (nombreIngrediente unComponente) == "sal" && (peso unComponente) > 2

aplicarTrucos::[Plato->Plato]->Plato->Plato
aplicarTrucos trucos especialidad = foldl (\platoActual truco -> truco platoActual) especialidad trucos

sumaPesoComponentes::[Componente]->Number
sumaPesoComponentes componentes = sum . map peso $ componentes

mejorParticipante :: Participante -> Participante -> Participante
mejorParticipante participante1 participante2
    |esMejorQue (cocinar participante1) (cocinar participante2) = participante1
    |otherwise = participante2

--- Funciones que piden los ejercicios

endulzar::Number->Plato->Plato
endulzar pesoIngrediente unPlato = condimentar "azucar" pesoIngrediente unPlato

salar::Number->Plato->Plato
salar pesoIngrediente unPlato = condimentar "sal" pesoIngrediente unPlato

darSabor::Number->Number->Plato->Plato
darSabor pesoSal pesoAzucar unPlato = (condimentar "azucar" pesoAzucar) . (condimentar "sal" pesoSal) $ unPlato

duplicarPorcion::Plato->Plato
duplicarPorcion unPlato = unPlato{componentes = map(modificarPeso (*2))(componentes unPlato)}

simplificar::Plato->Plato
simplificar unPlato
    | esComplejo unPlato = unPlato{dificultad=5, componentes= sinComponentesMenores . componentes $ unPlato }
    | otherwise = unPlato

--- Knowledge

esVegano::Plato->Bool
esVegano unPlato = not (any (tieneIngrediente unPlato) ["carne","huevo","leche","queso","manteca","yogur","helado","crema"])

esSinTacc::Plato->Bool
esSinTacc unPlato = not (tieneIngrediente unPlato "harina")

esComplejo::Plato->Bool
esComplejo unPlato = (length (componentes unPlato)) >5 && (dificultad unPlato)>7

noAptoHipertension::Plato->Bool
noAptoHipertension unPlato = any salado (componentes unPlato)

--- Modeling

pepe::Participante
pepe = Participante{nombre="Pepe Ronccino", trucosDeCocina=[darSabor 2 5, simplificar, duplicarPorcion], especialidad=wondertart}

wondertart::Plato
wondertart = Plato{dificultad = 8, componentes = [distillery_Dough, desert_Limes, gnome_Berries, icy_Sugar_Cubes, pineapple_Mint, soul, sal]}

distillery_Dough::Componente
distillery_Dough = Componente{nombreIngrediente = "Distillery Dough", peso = 80}

desert_Limes::Componente
desert_Limes = Componente{nombreIngrediente = "Desert Limes", peso = 40}

gnome_Berries::Componente
gnome_Berries = Componente{nombreIngrediente = "Gnome Berries", peso = 15}

icy_Sugar_Cubes::Componente
icy_Sugar_Cubes = Componente{nombreIngrediente = "Icy Sugar Cubes", peso = 8}

pineapple_Mint::Componente
pineapple_Mint = Componente{nombreIngrediente = "Pineapple Mint", peso = 23}

soul::Componente
soul = Componente{nombreIngrediente = "Soul", peso = 10000}

sal::Componente
sal = Componente{nombreIngrediente = "sal", peso = 5}

--- Time to cook

cocinar::Participante->Plato
cocinar unParticipante = aplicarTrucos (trucosDeCocina unParticipante) (especialidad unParticipante)

esMejorQue::Plato->Plato->Bool
esMejorQue unPlato otroPlato = dificultad unPlato > dificultad otroPlato && sumaPesoComponentes (componentes unPlato) < sumaPesoComponentes (componentes otroPlato)

participanteEstrella::[Participante]->Participante
participanteEstrella unosParticipantes = foldl1 mejorParticipante unosParticipantes