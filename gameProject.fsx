
 // Part 1: Data Model Design

type Details = {
    Name: string
    Description: string
}

type Item = {
    Details: Details
}

type RoomId = RoomId of string

type Exit =
    | NoExit of string option
    | PassableExit of string * RoomId
    | LockedExit of string * Item * Exit

type Exits = {
    North: Exit
    South: Exit
    East: Exit
    West: Exit
}

type Room = {
    Id: RoomId
    Details: Details
    Items: Item list
    Exits: Exits
}

type Player = {
    Details: Details
    Inventory: Item list
    Location: RoomId
}

type World = {
    Rooms: Map<RoomId, Room>
    Player: Player
}



 // Part 2: Initialize the Game World

// Create the shiny key
let key = {
    Details = {
        Name = "A shiny key"
        Description = "This key looks like it could open a nearby door."
    }
}


// Create the center room
let centerRoom = {
    Id = RoomId "center"
    Details = {
        Name = "A central room"
        Description = "You are standing in a central room with exits in all directions. A single brazier lights the room."
    }
    Items = []
    Exits = {
        North = PassableExit (
            "You see a darkened passageway to the north.",
            RoomId "north1"
        )
        South = PassableExit (
            "You see door to the south. A waft of cold air hits your face.",
            RoomId "south1"
        )
        East = LockedExit (
            "You see a locked door to the east.",
            key,
            PassableExit (
                "You see an open door to the east.",
                RoomId "east1"
            )
        )
        West = PassableExit (
            "You see an intreresting room to the west.",
            RoomId "west1"
        )
    }
}



let northRoom = {
    Id = RoomId "north1"
    Details = {
        Name = "A dark room"
        Description = "You are standing in a very dark room. You hear the faint sound of rats scurry along the floor."
    }
    Items = []
    Exits = {
        North = NoExit None
        South = PassableExit (
            "You see an dimly lit room to the south.",
            RoomId "center"
        )
        East = NoExit None
        West = NoExit None
    }
}


 // South Room
let southRoom = {
    Id = RoomId "south1"
    Details = {
        Name = "A cold room"
        Description = "You are standing in room that feels very cold. Your breath instantly turns into a white puff."
    }
    Items = []
    Exits = {
        North = PassableExit (
            "You see an exit to the north. That room looks numch warmer.",
            RoomId "center"
        )
        South = NoExit None
        East = NoExit None
        West = NoExit None
    }
}


 // West Room
let westRoom = {
    Id = RoomId "west1"
    Details = {
        Name = "A cozy room"
        Description = "This room seems very cozy, as if someone had made a home here. Various personal belongings are strewn about."
    }
    Items = [key]
    Exits = {
        North = NoExit None
        South = NoExit None
        East = PassableExit (
            "You see a doorway back to the lit room.",
            RoomId "center"
        )
        West = NoExit None
    }
}


 // East Room
let eastRoom = {
    Id = RoomId "east1"
    Details = {
        Name = "An open meadow"
        Description = "You are in an open meadow. The sun is bright and it takes some time for your eyes to adjust."
    }
    Items = []
    Exits = {
        North = NoExit None
        South = NoExit None
        East = NoExit None
        West = PassableExit (
            "You see stone doorway to the west. Why would you want to go back there?",
            RoomId "center"
        )
    }
}


 // Test all five rooms
let allRooms = [
    centerRoom
    northRoom
    southRoom
    westRoom
    eastRoom
]


 // Create the player
let player = {
    Details = {
        Name = "Luke"
        Description = "Just your average adventurer."
    }
    Inventory = []
    Location = RoomId "center"
}


 // Convert the room list into a map
let roomMap =
    allRooms
    |> List.map (fun room -> room.Id, room)
    |> Map.ofList


 // Create the game world
let gameWorld = {
    Rooms = roomMap
    Player = player
}


 


 // Part 3: Game Logic

type Direction =
    | North
    | South
    | East
    | West

let north = North
let south = South
let east = East
let west = West


// Find a room using its ID
let getRoom roomId world =
    Map.find roomId world.Rooms

// Find the player's current room
let getCurrentRoom world =
    getRoom world.Player.Location world

// Find the exit in a particular direction
let getExit direction room =
    match direction with
    | North -> room.Exits.North
    | South -> room.Exits.South
    | East -> room.Exits.East
    | West -> room.Exits.West

// Update the player's information
let updatePlayer player world =
    { world with Player = player }

// Update a room in the world
let updateRoom room world =
    { world with
        Rooms = Map.add room.Id room world.Rooms }


 


 // Move the player in a direction
let move direction world =
    let room = getCurrentRoom world
    let exit = getExit direction room

    match exit with
    | NoExit message ->
        printfn "You cannot go that way."
        match message with
        | Some text -> printfn "%s" text
        | None -> ()
        world

    | PassableExit (message, roomId) ->
        printfn "%s" message

        let newPlayer =
            { world.Player with Location = roomId }

        updatePlayer newPlayer world

    | LockedExit (message, _, _) ->
        printfn "%s" message
        printfn "The door is locked."
        world


 // Describe the current room
let describeCurrentRoom world =
    let room = getCurrentRoom world

    printfn "\n%s" room.Details.Name
    printfn "%s" room.Details.Description

    if List.isEmpty room.Items then
        printfn "There are no items in this room."
    else
        printfn "Items in this room:"
        for item in room.Items do
            printfn "- %s" item.Details.Name

    world

   

 // Pick up an item from the current room
let takeItem item world =
    let room = getCurrentRoom world

    if List.contains item room.Items then
        let newRoom = {
            room with
                Items = List.filter ((<>) item) room.Items
        }

        let newPlayer = {
            world.Player with
                Inventory = item :: world.Player.Inventory
        }

        printfn "You picked up %s." item.Details.Name

        world
        |> updateRoom newRoom
        |> updatePlayer newPlayer
    else
        printfn "That item is not in this room."
        world


 // Display the player's inventory
let showInventory world =
    printfn "\nInventory:"

    if List.isEmpty world.Player.Inventory then
        printfn "Your inventory is empty."
    else
        for item in world.Player.Inventory do
            printfn "- %s" item.Details.Name

    world


 // Update an exit in a room
let setExit direction newExit exits =
    match direction with
    | North -> { exits with North = newExit }
    | South -> { exits with South = newExit }
    | East -> { exits with East = newExit }
    | West -> { exits with West = newExit }


 // Unlock a door using an item
let unlock direction world =
    let room = getCurrentRoom world
    let exit = getExit direction room

    match exit with
    | LockedExit (_, requiredItem, nextExit) ->
        if List.contains requiredItem world.Player.Inventory then
            let newExits =
                setExit direction nextExit room.Exits

            let newRoom = {
                room with Exits = newExits
            }

            printfn "You unlocked the door!"
            updateRoom newRoom world
        else
            printfn "You need the key to unlock this door."
            world

    | PassableExit _ ->
        printfn "This exit is already open."
        world

    | NoExit _ ->
        printfn "There is no door to unlock."
        world


 // Test 1: Move South
printfn "\n--- Test 1: Move South ---"

gameWorld
|> move south
|> describeCurrentRoom
|> ignore

// Test 2: Complete Adventure
printfn "\n--- Test 2: Complete Adventure ---"

gameWorld
|> move west
|> describeCurrentRoom
|> takeItem key
|> showInventory
|> move east
|> unlock east
|> move east
|> describeCurrentRoom
|> ignore

