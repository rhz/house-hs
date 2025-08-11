{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE FlexibleContexts          #-}
{-# LANGUAGE TypeFamilies              #-}

module Main (main) where

import Diagrams.Prelude hiding (union)
import Diagrams.Backend.Cairo.CmdLine
import Diagrams.TwoD.Path.Boolean
import Data.Text.Format
import Data.Text.Lazy.Builder (toLazyText)
import qualified Data.Text.Lazy as L
import Web.FontAwesomeType

type Dg = Diagram B

-- Utility functions
-- snugTR, snugTL :: (InSpace V2 n a, Fractional n, Alignable a, Traced a, HasOrigin a) => a -> a
-- snugTR = snugT . snugR
-- snugTL = snugT . snugL

text' :: Double -> String -> Dg
text' n s = text s # fc white # fontSize (global n) # font "cmcsc10"
text12 = text' 12

dimText :: Real a => Int -> a -> Dg
dimText decs = text' 8 . L.unpack . toLazyText . fixed decs

faText :: FontAwesome -> Dg
faText icon = text [(fontAwesomeChar icon)] # fc white # fontSize (global 18)
                                            # font "FontAwesome5Free-Regular"

rotate_90 :: Dg -> Dg
rotate_90 = rotate (-90 @@ deg)

ori :: Dg -> Dg
ori = atop $ circle 2 # fc red

annotateDim'' :: Double -> Double -> Dg
annotateDim'' offset d = center bdRule <> dimText 0 d # translateY offset
  where bdDim = arrowV' (with & arrowTail .~ dart'
                              & lengths .~ global 5)
                        (unitX ^* d)
        bdRule = vrule 5 ||| bdDim ||| vrule 5

annotateDim, annotateDim' :: Double -> Dg
annotateDim = annotateDim'' 8
annotateDim' = annotateDim'' (-10)

placeOnName :: IsName a => a -> Dg -> Dg -> Dg
placeOnName name d = withName name (atop . place d . location)

nameAlign :: String -> (Dg -> Dg) -> Dg -> Dg
nameAlign name alignment d = composeAligned alignment comb [d]
  where comb xs = head xs # named name

interiorWallThickness = 10
interiorWall = rect interiorWallThickness

-- rightTriangle a c = polygon (with & polyType .~ pT)
--   where pT = PolySides [acosA (a/c)] [a, c]

-- bedroom
bedsideTable = rect 50 40
pillow = roundedRect 70 40 5
mueblecitoCafe = rect 56 33
bed = rect 170 210

bedCo :: Dg
bedCo = hsep 10 [bt, bedAndCafe, bt]
  where bt = alignT bedsideTable
        bedAndCafe = vcat [bedWithPillows, strutY 10, mueblecitoCafe]
        bedWithPillows = bed # alignT <> (strutY 10 === pillows)
        pillows = hcat [pillow, strutX 10, pillow] # centerXY # alignT

ropero = (rect 102 52 <> text12 "ropero") # nameAlign "ropero.TR" alignTR
comoda =  rect 124 43 <> text12 "comoda"

bedroom :: Dg
bedroom = (strutY 2 === bedCo) ||| strutX 30 ||| alignT roperos
  where roperos = (alignT ropero ||| alignT comoda) # rotate_90

-- living room
barra = (rect 282 44 <> text12 "barra") # rotate_90
sofa = rect 200 105 <> text12 "sofa"
mesita = circle 25
sillon = polygon (with & polyType .~ pT & polyOrient .~ OrientV) <> text12 "sillon"
  where pT = PolySides [halfTurn ^-^ acosA (6/80), quarterTurn ^-^ asinA (6/80)]
                       [82, 80, 70]
librero = rect 100 40 <> text12 "librero"

living :: Dg
living = alignBL librero # named "librero.BL" ||| strutX 50
  ||| alignB (sillon === strutY 60 === mesita === strutY 30)
  ||| strutX 10 ||| alignBL sofa # named "sofa.BL"
  ||| strutX 40 ||| alignBR barra # named "barra.BR"

-- bathroom
bathroomSpace = 25
interiorDoorWidth = 70
bathroomWidth = 135

bathroomWallRWidth1 = 115
bathroomWallRWidth2 = height shower + bathroomSpace*3 + height faucet + height toilet -
  interiorDoorWidth - bathroomWallRWidth1 + interiorWallThickness
bathroomWallRWidth = bathroomWallRWidth1 + interiorDoorWidth + bathroomWallRWidth2

bathroomWallR = interiorWall bathroomWallRWidth1 # nameAlign "bathroomWallR1.BL" alignBL
  === strutY interiorDoorWidth
  === interiorWall bathroomWallRWidth2
bathroomWallB = interiorWall bathroomWidth # rotate_90

shower = square 85 # nameAlign "ducha.TR" alignTR <> text12 "ducha"
faucet = rect 50 40 # rotate_90
toilet = rect 70 40 <> text12 "wc"

bathroom :: Dg
bathroom = hcat $ map alignT [leftSide, bathroomWallR]
  where leftSide = vsep bathroomSpace $
          map alignL [shower, faucet, toilet, bathroomWallB]

-- storage
exteriorWallThickness = 16
houseDepth = 610
houseWidth = 976-4 -- 4 is the thickness of 2 plywood sheets
innerHouseDepth = houseDepth - exteriorWallThickness*2
innerHouseWidth = houseWidth - exteriorWallThickness*2
storageWallRWidth1 = 85
storageWallRWidth2 = innerHouseDepth - bathroomWallRWidth -
  interiorDoorWidth - storageWallRWidth1

storageWallR1 = interiorWall storageWallRWidth1 # nameAlign "storageWallR1.TL" alignTL
storageWallR2 = interiorWall storageWallRWidth2
storageWallR = storageWallR2' === strutY interiorDoorWidth === storageWallR1
  where storageWallR2' = nameAlign "storageWallR2.BR" alignBR storageWallR2

lavadora, fridge, pantry :: Dg
lavadora = rect 53 58
fridge = rect 55 50 # rotate_90
pantry = (rect 50 160 <> text12 "despensa" # rotateBy (1/4)) #
  nameAlign "pantry.BL" alignBL

storage :: Dg
storage = alignB (pantry === strutY 10 === fridge)
  ||| strutX (bathroomWidth - width fridge - width lavadora)
  ||| alignB wallAndLavadora
  where wallAndLavadora = alignTL storageWallR <> alignTR (strutY 5 === lavadora)

-- kitchen
lavaplatos = rect 116 51 <> text12 "lavaplatos"
meson :: Dg
meson = nameAlign "meson.TR" alignTR $
  strokePath . union Winding . mconcat $
  map alignTR [rect 300 60, rect 60 160]
mesonConLavaplatos = alignTL meson <> alignTL (lavaplatos # frame 5)

silla = square 53
mesa = circle 56
mesaConSillas = appends mesa sdirs
  where dirs = iterate (rotateBy (1/5)) unitY
        sdirs = zip dirs . take 5 $ iterate (rotateBy (1/5)) silla

kitchen :: Dg
kitchen = alignBR mesonConLavaplatos <> alignT mesaConSillas # translateY (-50)

cocina, cerco, cocinaConCerco :: Dg
cocina = rect 74 57 # rotate_90 <> faText FaFire # translateX (-2)
cerco = rect 128 $ storageWallRWidth2 + bathroomWallRWidth2 - 40*2
cocinaConCerco = alignL cerco <> alignL cocina # translate (25 ^& 20)
cercoDoorGapWidth = 40

-- entrance
entranceFloor = square 100 # nameAlign "entrance.BR" alignBR
colgador = circle 33
entrance = strutX 40 ||| entranceFloor ||| strutX 20 ||| colgador

-- exterior walls
insideExteriorWall, outsideExteriorWall :: Dg
insideExteriorWall = rect innerHouseWidth innerHouseDepth # lw thin
outsideExteriorWall = rect houseWidth houseDepth # lw thin

-- chimney
chimneyX = exteriorWallThickness + bathroomWidth + interiorWallThickness
  + 30 + 12.7 -- 12.7 cm is half the width of a 5 inches chimney pipe
chimneyY = exteriorWallThickness + storageWallRWidth1 + interiorDoorWidth
  + cercoDoorGapWidth + height cerco / 2 + 20 + height cocina / 2 - 5 - 12.7
chimneyXproj = hrule (chimneyX + 14 + 12.7) # dashingG [2, 2] 0 # lwG 0.01
chimneyYproj = vrule (chimneyY + 14 + 12.7) # dashingG [2, 2] 0 # lwG 0.01

-- house
house :: Dg
house = placeOnName "meson.TR" (alignR mesonRuleH # translateY 30) $
        placeOnName "meson.TR" (alignT mesonRuleV # translateX 10) $
        placeOnName "cerco.TL" (alignL cercoRuleH # translateY 10) $
        placeOnName "house.TL" (alignL bathroomRuleH # translateY 30) $
        placeOnName "house.TL" (alignT bathroomRuleV # translateX (-30)) $
        placeOnName "house.TR" (alignR bedroomRule # translateY 30) $
        placeOnName "librero.BL" (alignL libreroRuleH # translateY (-30)) $
        placeOnName "sofa.BL" (alignL sofaRuleH # translateY (-30)) $
        placeOnName "barra.BR" (alignR barraRuleH # translateY (-30)) $
        placeOnName "barra.BR" (alignB barraRuleV # translateX 30) $
        placeOnName "ducha.TR" (alignT duchaRuleV # translateX 10) $
        placeOnName "ropero.TR" (alignB roperoRuleV # translateX 30) $
        placeOnName "ropero.TR" (alignT comodaRuleV # translateX 30) $
        -- placeOnName "pantry.BL" (alignB pantryRuleV # translateX (-30)) $
        placeOnName "oew.BL" (alignB chimneyRuleV # translateX (-14)) $
        placeOnName "oew.BL" (alignL chimneyRuleH # translateY (-14)) $
        placeOnName "oew.BL" (alignL chimneyXproj # translate (-14 ^& (-chimneyY))) $
        placeOnName "oew.BL" (alignB chimneyYproj # translate (chimneyX ^& (-14))) $
        placeOnName "bathroomWallR1.BL" (alignB bathroomWallR1Rule # translateX (-10)) $
        placeOnName "bathroomWallR1.BL" (bathroomDoorArc :: Dg) $
        placeOnName "storageWallR1.TL" (alignT storageWallR1Rule # translateX (-10)) $
        placeOnName "storageWallR1.TL" (storageDoorArc :: Dg) $
        placeOnName "storageWallR2.BR" (alignB cercoDoorGapRule # translateX 10) $
        placeOnName "storageWallR2.BR" (alignBL cocinaConCerco' # translateY cercoDoorGapWidth) $
        placeOnName "entrance.BR" (mainDoorArc # translateX (-5)) $
        placeOnName "oew.BL" (alignB houseRuleV # translateX (-44)) $
        placeOnName "oew.BL" (alignL houseRuleH # translateY (-44)) $
        -- placeOnName "oew.BL" (alignL ewRuleH # translateY (-14)) $
        full
  where tl = alignTL insideExteriorWall # named "house.TL" <> alignTL bathroomAndKitchen
        bathroomAndKitchen = alignTR bathroom <> alignTL kitchen
        tr = alignTR tl # named "house.TR" <> alignTR bedroom
        br = alignBR tr <> alignBR living
        bl = alignBL br <> alignBL storageAndEntrance
        storageAndEntrance = alignBR storage <> alignBL entrance
        full = oew <> center bl
        oew = nameAlign "oew.BL" alignBL outsideExteriorWall
        -- rules
        bedroomRule = annotateDim $ width bedroom
        bathroomRuleH = annotateDim bathroomWidth
        bathroomRuleV = annotateDim (height bathroom - interiorWallThickness) # rotateBy (1/4)
        mesonRuleH = width meson # annotateDim
        mesonRuleV = height meson # annotateDim # rotateBy (3/4)
        cercoRuleV = height cerco # annotateDim # rotateBy (3/4)
        cercoRuleH = width cerco # annotateDim
        cocinaConCerco' = hsep 10 [ccc, cercoRuleV]
        ccc = nameAlign "cerco.TL" alignTL cocinaConCerco
        -- ewRuleH = annotateDim' exteriorWallThickness
        libreroRuleH = width librero # annotateDim'
        sofaRuleH = width sofa # annotateDim'
        barraRuleH = width barra # annotateDim'
        barraRuleV = height barra # annotateDim # rotateBy (3/4)
        duchaRuleV = height shower # annotateDim # rotateBy (3/4)
        roperoRuleV = width ropero # annotateDim # rotateBy (3/4)
        comodaRuleV = width comoda # annotateDim # rotateBy (3/4)
        -- pantryRuleV = height pantry # annotateDim # rotateBy (1/4)
        bathroomWallR1Rule = annotateDim bathroomWallRWidth1 # rotateBy (1/4)
        houseRuleV = height outsideExteriorWall # annotateDim # rotateBy (1/4)
        houseRuleH = width outsideExteriorWall # annotateDim'
        storageWallR1Rule = annotateDim storageWallRWidth1 # rotateBy (1/4)
        cercoDoorGapRule = annotateDim cercoDoorGapWidth # rotateBy (3/4)
        chimneyRuleH = annotateDim' chimneyX
        chimneyRuleV = annotateDim chimneyY # rotateBy (1/4)
        -- doors
        storageDoorArc = arc' interiorDoorWidth (direction unit_X) (-1/4 @@ turn)
        bathroomDoorArc = arc' interiorDoorWidth (direction unit_X) (1/4 @@ turn)
        mainDoorArc = arc' 90 (direction unit_X) (-1/4 @@ turn)

bgColour = sRGB24 46 40 40

houseStyle :: Style (V Dg) (N Dg)
houseStyle = mempty # lc white # lw ultraThin

main :: IO ()
main = do
  putStrLn "Generating diagram..."
  mainWith $ house # applyStyle houseStyle # bgFrame 20 bgColour
  putStrLn "Done."
