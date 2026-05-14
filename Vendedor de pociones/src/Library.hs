module Library where
import PdePreludat
import qualified Data.Bool as Guerrero

data Heroe = UnHeroe{
    
    vida :: Number,
    ataque :: Number,
    defensa :: Number

} deriving Show

caballero :: Heroe
caballero = UnHeroe{
    vida = 1000,
    ataque = 50,
    defensa = 20
}

pepita :: Heroe
pepita = UnHeroe{
    vida = 1001,
    ataque = 51,
    defensa = 21
}

wachin :: Heroe
wachin = UnHeroe{

    vida = 1,
    defensa = 1,
    ataque = 1
}

poderHeroe :: Heroe -> Number
poderHeroe heroe = 3 * defensa heroe + ataque heroe + vida heroe / 2

type Modificacion = Number -> Number

cambiarVida :: Modificacion -> Heroe -> Heroe
cambiarVida modificacion heroe = heroe{vida = modificacion(vida heroe)}

cambiarDefensa :: Modificacion -> Heroe -> Heroe
cambiarDefensa modificacion heroe = heroe{defensa = modificacion(defensa heroe)}

cambiarAtaque :: Modificacion -> Heroe -> Heroe
cambiarAtaque modificacion heroe = heroe{ataque = modificacion(ataque heroe)}

sumarVida :: Number -> Heroe -> Heroe
sumarVida cantidad heroe = cambiarVida (\x -> x + cantidad) heroe

type Pocion = Heroe -> Heroe

pocionBase :: Pocion
pocionBase heroe = heroe{vida = vida heroe + 10}

pocionPremium :: Pocion
pocionPremium = pocionBase.pocionBase

crazyPotion :: Pocion
crazyPotion = sumarTercioVida.pocionBase.duplicarAtaque

duplicarAtaque :: Heroe -> Heroe
duplicarAtaque heroe = heroe{ataque = ataque heroe * 2}

sumarTercioVida :: Heroe -> Heroe
sumarTercioVida heroe = heroe{vida = vida heroe * 1.33}

agua :: Pocion
-- agua heroe = heroe
agua = id -- esto es una forma mejor, pero la mia es la de arriba

esPoderoso :: Heroe -> Bool
esPoderoso heroe = poderHeroe heroe > 100

pocionElite :: Heroe -> Heroe
pocionElite heroe 
    |esPoderoso heroe = cambiarDefensa (\x -> x * 10) heroe
    |otherwise = agua heroe

pocionArtesanal :: Number -> Pocion
pocionArtesanal cantidad heroe = pocionBase ((modificarAtaqueHeroe cantidad (pocionBase heroe)))

modificarAtaqueHeroe :: Number -> Heroe -> Heroe
modificarAtaqueHeroe cantidad heroe = heroe{ataque = ataque heroe / cantidad}


pocionArriesgada :: Pocion
pocionArriesgada = pocionBase.(cambiarDefensa (\x -> 3)).crazyPotion

licuadoDePociones :: Pocion -> Pocion
licuadoDePociones pocion = pocionArtesanal(10).pocion.pocionBase

aumentoDefensaSegunAtaque :: Heroe -> Heroe
aumentoDefensaSegunAtaque heroe 
    |ataque heroe > 100 = cambiarDefensa (\x -> x + 50) heroe
    |ataque heroe >= 50 && ataque heroe < 100 = cambiarDefensa (\x -> x + 30) heroe
    |ataque heroe < 50 = cambiarDefensa (\x -> x + 10) heroe

pocionGradual :: Pocion
pocionGradual = pocionArtesanal(5).aumentoDefensaSegunAtaque

masDefensaQueVida :: Heroe -> Bool
masDefensaQueVida heroe = defensa heroe > vida heroe

pocionVampirica :: Pocion
pocionVampirica heroe
    |masDefensaQueVida heroe = heroe{defensa = defensa heroe - 20, vida = vida heroe + 40}
    |otherwise  = heroe{vida = vida heroe - 10, ataque = ataque heroe + 30}


