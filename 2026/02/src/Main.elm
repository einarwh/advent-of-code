module Main exposing (..)

{- Advent of Code 2026. Day 2: Fulminating Farmland -}

import Browser 
import Html exposing (Html)
import Html.Attributes
import Html.Events exposing (onClick)
import Dict exposing (Dict)
import Svg exposing (..)
import Svg.Attributes exposing (..)
import Time

defaultTickInterval : Float
defaultTickInterval = 100

-- MAIN

main : Program () Model Msg
main =
  Browser.element
    { init = init
    , view = view
    , update = update
    , subscriptions = subscriptions }

-- MODEL

type DataSource = Input | Sample

type alias Model = 
  { dataSource : DataSource 
  , program : List Char
  , totalDistance : Int 
  , distance : Int  
  , waypoint : Char 
  , originalProgramLength : Int 
  , rearranged : Bool 
  , paused : Bool 
  , finished : Bool 
  , tickInterval : Float 
  , message : String
  , debug : String }

sample : String 
sample = "roygbv"

input : String 
input = "ovrvgogrovygooyoggoyyygvyvgogorygrggooyogyrrvggggroogggogrvvgggyvygvogrvvooovggryoooggorgogoygrrrrogvoooyovvvoorvyggyygrooogoooyygyygyvrrvyovgryvggvoryyogvvovyvgryorrrggovygvyvyorrogoroovvyoggyoyyoyovvgovoorgvrrrgooogvgvyrvvvoyyggyvgrvgvryyoyyryvggvrvoryogggogroogvygyorgyyyogrygogyyvoogrgvggoovvgoovygrggyoyrrvogooyrgygogygggogoyvyovoggryvogyovyorggggoggrygooyyooyyygryrvgogggovoororggyogorygggvyryrogoyovgyrvoygogoyvrvvyooyooogvoovvvyoogrroovorrgooggggggovrgoovooryvyyryrorvgvyrgrgrgooygygorogygggovyrvygogyygrrrgggygrooorgovygoryyoyoooyvgygvrvrvgoyoyogygrogyogrogoyvgoroggygvgvoroyvroyrgvoyorrorroygrgovgvooyrrvyrrvgvyovyyoryogrygrrgvygogvyrogvvogyovoygrgvoyggoogovyyygyvyroryrvvvyyyorvygooggrvggrryoyvrrrrgygyoroorgrygyrrgrvgovyoooygrroovyvogyvvvrgvryggyyggryoovyvygrryoroggvrygggoogogyvyrgoggrgoyorrggvgorgvorrorogrovvvoyyygogvggrovvyyvrooyygoygryrgrgrgyogvogoggyovovovrrygrvoogyvrgyvrryvyoyygvvyogyryroyrryvogvogvygyyrvgoovrgoogygyyvogoovorrgyyyyvgggvrovgooovvrororvvoyrvogvgovovryvgygoygogggggvgvygooyovyr"

createLinks : List Int -> Dict Int Int 
createLinks cups = 
  cups 
  |> List.indexedMap (\i c -> ((i + 1) |> modBy (List.length cups), c))
  |> List.map (\(i, c) -> (c, cups |> itemAt i |> Maybe.withDefault 0))
  |> Dict.fromList 

initModel : Bool -> DataSource -> Model 
initModel rearranged dataSource = 
  let
    data = 
      case dataSource of 
        Sample -> sample 
        Input -> input
    program = data |> String.toList
  in 
    { dataSource = dataSource
    , program = if rearranged then rearrange program else program 
    , originalProgramLength = List.length program 
    , totalDistance = 0
    , distance = 0   
    , waypoint = 'r' 
    , rearranged = rearranged
    , paused = True
    , finished = False 
    , tickInterval = defaultTickInterval
    , message = ""
    , debug = "" }

init : () -> (Model, Cmd Msg)
init _ =
  (initModel False Input, Cmd.none)

-- UPDATE

type Msg = 
  Tick 
  | Step 
  | Faster 
  | Slower 
  | ToggleRearranged 
  | TogglePlay 
  | UseDataSource DataSource
  | Reset 

rearrangeLoop : List Char -> Char -> Dict Char Int -> List Char
rearrangeLoop acc current lookup = 
  if Dict.isEmpty lookup then 
    acc 
  else 
    case Dict.get current lookup of 
      Just count -> 
        let 
          nextAcc = acc ++ (List.repeat count current)
          nextLookup = Dict.remove current lookup 
        in 
          rearrangeLoop nextAcc (nextByPriority current) nextLookup 
      Nothing -> 
        rearrangeLoop acc (nextByPriority current) lookup 

createLookupLoop : Dict Char Int -> List Char -> Dict Char Int
createLookupLoop lookup program = 
  case program of 
    [] -> lookup 
    h :: t -> 
      case Dict.get h lookup of 
        Nothing -> 
          createLookupLoop (Dict.insert h 1 lookup) t 
        Just count -> 
          createLookupLoop (Dict.insert h (1 + count) lookup) t

createLookup : List Char -> Dict Char Int 
createLookup program = 
  createLookupLoop Dict.empty program 

rearrange : List Char -> List Char 
rearrange program =
  let 
    lookup = createLookup program 
  in 
    rearrangeLoop [] 'r' lookup 

updateReset : Model -> Model
updateReset model = 
  initModel model.rearranged model.dataSource

nextWaypoint : Char -> Char 
nextWaypoint waypoint = 
  case waypoint of 
    'r' -> 'o'
    'o' -> 'y'
    'y' -> 'g'
    'g' -> 'b'
    'b' -> 'v'
    'v' -> 'r'
    _ -> 'r'

nextByPriority : Char -> Char 
nextByPriority waypoint = 
  case waypoint of 
    'r' -> 'v'
    'o' -> 'r'
    'y' -> 'o'
    'g' -> 'y'
    'b' -> 'g'
    'v' -> 'b'
    _ -> 'r'    

updateStep : Model -> Model
updateStep model = 
  case model.program of 
    [] -> { model | finished = True }
    pos :: rest -> 
      let 
        distance = model.distance + 1
        waypoint = nextWaypoint model.waypoint
      in 
        if pos == waypoint then 
          { model | distance = 0, totalDistance = model.totalDistance + distance, waypoint = waypoint, program = rest }
        else 
          { model | distance = distance, waypoint = waypoint }

updateTogglePlay : Model -> Model
updateTogglePlay model = 
  if model.finished then 
    let 
      m = initModel model.rearranged model.dataSource
    in 
      {m | paused = False }
  else 
    { model | paused = not model.paused }

updateToggleRearranged : Model -> Model
updateToggleRearranged model = 
  initModel (not model.rearranged) model.dataSource 

updateDataSource : DataSource -> Model -> Model
updateDataSource dataSource model = 
  initModel model.rearranged dataSource 

update : Msg -> Model -> (Model, Cmd Msg)
update msg model =
  case msg of
    Reset -> 
      (updateReset model, Cmd.none)
    Tick ->
      (updateStep model, Cmd.none)
    Step ->
      (updateStep model, Cmd.none)
    ToggleRearranged -> 
      (updateToggleRearranged model, Cmd.none)
    TogglePlay -> 
      (updateTogglePlay model, Cmd.none)
    Faster -> 
      ({model | tickInterval = model.tickInterval / 2 }, Cmd.none)
    Slower -> 
      ({model | tickInterval = model.tickInterval * 2 }, Cmd.none)
    UseDataSource dataSource -> 
      (updateDataSource dataSource model, Cmd.none)

-- SUBSCRIPTIONS

subscriptions : Model -> Sub Msg
subscriptions model =
  let 
    tickSub = if model.paused || model.finished then Sub.none else Time.every model.tickInterval (\_ -> Tick)
  in 
    tickSub

-- VIEW

toScale : Float -> String 
toScale v = 160 * v |> String.fromFloat 

toCssClass: Char -> String 
toCssClass colorChar = 
  -- roygbv
  case colorChar of 
    'r' -> "aoc-2026-02-red adaptive"
    'o' -> "aoc-2026-02-orange adaptive"
    'y' -> "aoc-2026-02-yellow adaptive"
    'g' -> "aoc-2026-02-green adaptive"
    'b' -> "aoc-2026-02-blue adaptive"
    'v' -> "aoc-2026-02-violet adaptive"
    _ -> "draw adaptive"

toCircleElements : Bool -> Bool -> Float -> Char -> List (Html Msg)
toCircleElements isFinished isCurrent angle colorChar = 
  let 
    cxPos = cos (degrees (90 - angle))
    cyPos = -1 * sin (degrees (90 - angle))
    cxStr = 160 * cxPos |> String.fromFloat 
    cyStr = 160 * cyPos |> String.fromFloat
    xStr = 160 * cxPos - 6.2 |> String.fromFloat
    yStr = 160 * cyPos + 6.5 |> String.fromFloat
    cssClass = toCssClass colorChar
    cc = circle [ class cssClass, cx cxStr, cy cyStr, r "20", stroke "currentcolor", fill "currentcolor" ] []
    -- txt = text_ [ x xStr, y yStr, fill "currentcolor" ] [ Html.text (String.fromChar colorChar) ]
    basicCircles = [ cc ]
  in
    if isCurrent then 
      let 
        fc = circle [ class "draw adaptive", cx cxStr, cy cyStr, r "24", stroke "none", fill "currentcolor" ] []
      in 
        fc :: basicCircles
    else if isFinished then 
        let 
          fc = circle [ class "draw-highlight adaptive", cx cxStr, cy cyStr, r "20", stroke "none", fill "currentcolor" ] []
        in 
          fc :: basicCircles
    else 
      basicCircles

toProgramCircleElements : List Char -> List (Html Msg)
toProgramCircleElements program = 
  case program of 
    [] -> [] 
    colorChar :: tail -> 
      let 
        cssClass = toCssClass colorChar
        cc = circle [ class cssClass, cx "0", cy "0", r "20", stroke "currentcolor", fill "currentcolor" ] []
      in 
        [ cc ]

toSvg : Model -> Html Msg
toSvg model =
  let
    waypoints = [ 'r', 'o', 'y', 'g', 'b', 'v' ] 
    waypoint = model.waypoint
    circleElements = 
      waypoints 
      |> List.indexedMap (\i wp -> toCircleElements model.finished (wp == waypoint) (toFloat (60 * i)) wp)
      |> List.concat
    programElements = 
      toProgramCircleElements model.program 
    elements = programElements ++ circleElements
  in
    svg
      [ viewBox "-200 -200 400 400"
      , width "400"
      , height "400"
      , Svg.Attributes.style "font-family:Source Code Pro,monospace"
      ]
      elements

itemAt : Int -> List a -> Maybe a 
itemAt index list = 
  list |> List.drop index |> List.head

view : Model -> Html Msg
view model =
  let
    -- dbgStr = String.fromList model.program
    dbgStr = model.debug
    distanceStr = "Distance: " ++ String.fromInt (model.distance)
    totalDistanceStr = "Distance: " ++ String.fromInt (model.totalDistance)
    remainingPercentage = toFloat (100 * List.length model.program) / toFloat model.originalProgramLength
    progress = 100 - round remainingPercentage
    progressStr = "Progress: " ++ String.fromInt progress ++ "%"
    playButtonText = "Play"
    svgElement = toSvg model 
  in 
    Html.table 
      [ Html.Attributes.align "center"
      , Html.Attributes.style "width" "100%"
      , Html.Attributes.style "font-family" "Courier New" ]
      [ Html.tr 
          [] 
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Courier New"
              , Html.Attributes.style "font-size" "32px"
              , Html.Attributes.style "padding" "20px"]
              [ Html.div [] [Html.text "Advent of Code 2026" ]
              , Html.div [] [Html.text "Day 2: Fulminating Farmlands" ] ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "padding-bottom" "10px" ]
              [ Html.a 
                [ Html.Attributes.href "https://adventofcode.com/2026/day/2" ] 
                [ Html.text "https://adventofcode.com/2026/day/2" ]
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Courier New"
              , Html.Attributes.style "font-size" "16px" ]
              [ 
                Html.input 
                [ Html.Attributes.type_ "radio", onClick (UseDataSource Input), Html.Attributes.checked (model.dataSource == Input) ] 
                []
              , Html.label [] [ Html.text "Input" ]
              , Html.input 
                [ Html.Attributes.type_ "radio", onClick (UseDataSource Sample), Html.Attributes.checked (model.dataSource == Sample) ] 
                []
              , Html.label [] [ Html.text "Sample" ]
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "padding" "10px" ]
              [ Html.button 
                [ Html.Attributes.style "width" "80px", onClick Reset ] 
                [ Html.text "Reset"]
              , Html.button 
                [ Html.Attributes.style "width" "80px", onClick Slower ] 
                [ Html.text "Slower" ] 
              , Html.button 
                [ Html.Attributes.style "width" "100px", onClick TogglePlay ] 
                [ if model.paused then Html.text playButtonText else Html.text "Pause" ] 
              , Html.button 
                [ Html.Attributes.style "width" "80px", onClick Faster ] 
                [ Html.text "Faster" ] 
              , Html.button 
                [ Html.Attributes.style "width" "80px", onClick Step ] 
                [ Html.text "Step" ] 
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center" ]
              [ Html.input 
                [ Html.Attributes.type_ "checkbox", onClick ToggleRearranged, Html.Attributes.checked model.rearranged ] 
                []
              , Html.label [] [ Html.text " Rearranged" ]
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Courier New"
              , Html.Attributes.style "font-size" "16px"
              , Html.Attributes.style "padding-top" "10px" ] 
              [ 
                -- Html.div [] [ Html.text distanceStr ]
                Html.div [] [ Html.text totalDistanceStr ]
              , Html.div [] [ Html.text progressStr ]
              ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Source Code Pro, monospace"
              , Html.Attributes.style "font-size" "20px"
              , Html.Attributes.style "padding" "10px" ] 
              [ 
                Html.div [] [ svgElement ]
              ] ] 
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Source Code Pro, monospace"
              , Html.Attributes.style "font-size" "24px"
              , Html.Attributes.style "padding" "0px" ] 
              [ 
                Html.div [] [ Html.text dbgStr ]
              ] ] 
              ]
