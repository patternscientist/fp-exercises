
(* DDPJR @patternscientist *) 

datatype instruction = Right
                     | Step of int

type itinerary = instruction list

datatype orientation = North | East | South | West

type position = int * int * orientation


fun turnRight((x,y,North) : position) : position = (x,y,East)
  | turnRight((x,y,East))  = (x,y,South)
  | turnRight((x,y,South)) = (x,y,West)
  | turnRight((x,y,West))  = (x,y,North)
  

fun move(n : int, (x,y,North) : position) : position = (x,y+n,North)
  | move(n,(x,y,East))  = (x+n,y,East)
  | move(n,(x,y,South)) = (x,y-n,South)
  | move(n,(x,y,West)) = (x-n,y,West)

fun getPosition([] : itinerary, p : position) : position = p
  | getPosition(Right  :: instructions, p) = getPosition(instructions, turnRight(p))
  | getPosition(Step n :: instructions, p) = getPosition(instructions, move(n,p))

fun reverse([] : itinerary) : itinerary = []
  | reverse(Right :: instructions)  = reverse(instructions) @ [Right,Right,Right]
  | reverse(Step n :: instructions) = reverse(instructions) @ [Step n]

fun goBack([] : itinerary) : itinerary = []
  | goBack(instructions) = [Right,Right] @ reverse(instructions) @
  [Right,Right]

(* testing goBack *)
val instructions : itinerary = [Step 2, Right, Step 2]
val origin : position = (0,0,North)
val (0,0,North) = getPosition(instructions @ goBack(instructions),origin)

