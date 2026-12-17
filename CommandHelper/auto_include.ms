#===============================================================================
#
#   Sample external MethodScript include. To use these functions, uncomment them.
#
#===============================================================================







proc _exampleI() {
    export('mccommand.idemp', 'clear')
    export('mouse.left.idemp', 'clear')
    export('mouse.right.idemp', 'clear')
    export('mccommand.text', 'dummy data')
    export('mouse.left.click', 'dummy data')
    export('mouse.right.click', 'dummy data')
    # Resync state. holo.drawn holds every cell this client has set to a non-background block. It is
    # kept if it already exists, so restarting the interval does not forget what is on the panels.
    if(is_null(import('holo.drawn'))) {
        export('holo.drawn', associative_array())
    }
    export('holo.session', '')
    export('holo.resync', null)
    set_interval(50, 0, closure(
        _get_frame()
    ))
}


proc _single_frame() {
    _get_frame()
}

# Ask the host to repaint: it clears every cell this client reports that it does not hold, and sends
# again every cell it does hold. Safe at any time; run it by hand whenever the picture looks wrong.
# The report is the cells drawn at this moment. Any drawn later come from the host, which knows them.
proc _resync() {
    export('holo.resync', array_keys(import('holo.drawn')))
}



proc _get_frame() {
    # One request at a time: the host holds each request until its next frame is ready, so another would
    # only queue behind it. A time, not a flag: CommandHelper runs neither closure after a fault that is
    # not an I/O error, and a flag would then stop the display for good. This one lets go after 2 s.
    if(time() - import('holo.sent', 0) < 2000) {
        return()
    }
    export('holo.sent', time())
    @url = 'http://192.168.1.50:8080/data'
    @isMe = pinfo()
    @thirdString = @isMe[1]

@observerLocation = concat(@thirdString[0],',',@thirdString[1],',',@thirdString[2])
@possibleLocationLookedAt = pcursor('nasuno') # Change me
@observedLocation = concat(@possibleLocationLookedAt[0],',',@possibleLocationLookedAt[1],',',@possibleLocationLookedAt[2])

# --- CAD gaze ray (WCS), independent of pcursor/observedLocation ---
@loc = ploc(player())
@yaw = @loc[4]
@pitch = @loc[5]
@yr = @yaw * 3.141592653589793 / 180
@pr = @pitch * 3.141592653589793 / 180
@gdx = -1 * sin(@yr) * cos(@pr)
@gdy = -1 * sin(@pr)
@gdz = cos(@yr) * cos(@pr)
@eyeStr = concat(@loc[0], ',', @loc[1] + 1.62, ',', @loc[2])
@gazeStr = concat(@gdx, ',', @gdy, ',', @gdz)

@latest_chat        = import('mccommand.text')
@latest_chat_idemp  = import('mccommand.idemp')
@mouse_right_coords = import('mouse.right.click')
@mouse_right_idemp  = import('mouse.right.idemp')
@mouse_left_coords  = import('mouse.left.click')
@mouse_left_idemp   = import('mouse.left.idemp')

# Short keys keep each request small; the host's RunHttpServer names them. The values are the strings
# built above, unrounded, as the plugins need them.
@data = array(
    'p': @observerLocation,
    'c': @observedLocation,
    'e': @eyeStr,
    'd': @gazeStr,
    'v': 'true',
    'w': @loc[3]
)
# A pair is left out only when both values are exactly the idle strings, which the host then sets
# itself, so it always holds what this client holds. !== is strict: same type and same text.
if(@latest_chat !== 'dummy data' || @latest_chat_idemp !== 'clear') {
    @data['m'] = array(@latest_chat, @latest_chat_idemp)
}
if(@mouse_right_coords !== 'dummy data' || @mouse_right_idemp !== 'clear') {
    @data['r'] = array(@mouse_right_coords, @mouse_right_idemp)
}
if(@mouse_left_coords !== 'dummy data' || @mouse_left_idemp !== 'clear') {
    @data['l'] = array(@mouse_left_coords, @mouse_left_idemp)
}
# Resync: the cells this client had drawn when the resync was asked for.
@sentResync = import('holo.resync')
if(!is_null(@sentResync)) {
    @data['s'] = @sentResync
}

http_request(@url, array(
    method: 'POST',
    headers: array(
        'Content-Type': 'application/json',
        # Stands in for CommandHelper's default "Connection: close", so one connection serves every frame
        # rather than a new one each 50 ms. The default Accept is 70 bytes the host never reads.
        'Connection': 'keep-alive',
        'Accept': '*/*'
    ),
    params: json_encode(@data),
    success: closure(@response){
        export('holo.sent', 0)
        @responseBody = @response['body']
        if(string_ends_with(@responseBody, 'END')) {
            assign(@splitStringArray, split('%', @responseBody))
            @nearingIndexString = array_get(@splitStringArray[0])
            assign(@stripped, replace(@nearingIndexString, "BEGIN", ""))
            assign(@parts, split("!", @stripped))

            @test = array_get(@parts[0])
            if((@test == 'clear') or(@test == 'dummy data')) {
                } else {
                    if(@test == @latest_chat_idemp) {
                        export('mccommand.idemp', 'clear')
                        export('mccommand.text', 'dummy data')
                    }
                }

            @test1 = array_get(@parts[1])
            if((@test1 == 'clear') or(@test1 == 'dummy data')) {
                } else {
                    if(@test1 == @mouse_right_idemp) {
                        export('mouse.right.idemp', 'clear')
                        export('mouse.right.click', 'dummy data')
                    }
                }

            @test2 = array_get(@parts[2])
            if((@test2 == 'clear') or(@test2 == 'dummy data')) {
                } else {
                    if(@test2 == @mouse_left_idemp) {
                        export('mouse.left.idemp', 'clear')
                        export('mouse.left.click', 'dummy data')
                    }
                }

            @stripENDfromThis = array_get(@splitStringArray[1])
            assign(@lastSplitStringArray, split('BEGIN', @nearingIndexString))
            @newArray = split('END', @stripENDfromThis)
            @INDEXstring = array_get(@lastSplitStringArray[1])
            @COORDINATESstring = array_get(@newArray[0])

            # The host has read this request's resync, so drop it.
            if(!is_null(@sentResync)) {
                export('holo.resync', null)
            }
            # A new host session means the host restarted and forgot what it drew, so resync. Asked
            # before this reply is drawn: its cells are the new host's own and need no report.
            if(@parts[3] != import('holo.session')) {
                export('holo.session', @parts[3])
                _resync()
            }
            _splitToBlackAndWhite(@COORDINATESstring)
        }
    },
    error: closure(@error){
        export('holo.sent', 0)
        msg('[DEBUG] HTTP Error: '.@error)
    }
))
}



proc _colorblocks(@segment, @blockType, @drawn, @tracked) {
    # One pass per cell: set the block, then note whether it now differs from its background.
    foreach(split(';', @segment), @cell) {
        @p = split(',', @cell)
        set_block(array(@p[0], @p[1], @p[2], 'world'), @blockType, false)
        if(@tracked) {
            @drawn[@cell] = 1
        } else {
            array_remove(@drawn, @cell)
        }
    }
}

proc _splitToBlackAndWhite(@theString) {
    # Set to false for glowstone/black_wool, or true to swap them
    @invert = true

    @bg = 'glowstone'
    @fg = 'black_wool'
    if(@invert) {
        @bg = 'black_wool'
        @fg = 'glowstone'
    }

    # The block for each segment, by position: Black, White, Yellow, WhiteDim, GreyLight, Grey, Brown, Red,
    # Orange, Lime, Green, Cyan, BlueLight, Blue, Purple, Magenta, Pink, then glowstone in the hollow and
    # air on a panel. Segments 0 and 3 hold background only (glowstone on a panel, air in the hollow), so
    # their cells leave holo.drawn; every other segment's cells join it. The host sends all 19, empty or
    # not. Now and then one of segments 0 to 16 ends with its two test blocks, the host's heartbeat. They
    # are not in the host's picture, so whether they end up tracked matters not: a later beat rewrites them.
    @types = array(@bg, @fg, 'yellow_wool', 'air', 'light_gray_wool', 'gray_wool',
                   'brown_wool', 'red_wool', 'orange_wool', 'lime_wool', 'green_wool', 'cyan_wool',
                   'light_blue_wool', 'blue_wool', 'purple_wool', 'magenta_wool', 'pink_wool',
                   @bg, 'air')
    @drawn = import('holo.drawn')
    foreach(split('#', @theString), @n, @segment) {
        if(@segment != '') {
            _colorblocks(@segment, @types[@n], @drawn, @n != 0 && @n != 3)
        }
    }
}
proc _get_location_array(@coordString) {
    @splitstring = split(",", @coordString)
    return(array(@splitstring[0], @splitstring[1], @splitstring[2], 'world'))
}

proc _batch_set_blocks(@locations, @blockType) {
    // Disable physics updates
    @physics = false

    // Set blocks without physics updates
    foreach(@locations, @loc) {
        set_block(@loc, @blockType, @physics)
    }

    // Manually trigger block updates for the affected locations
    #foreach(@locations, @loc) {
    #    set_block(@loc, @blockType, true)
    #}
}























/**
 * Returns the distance between two blocks, or any other 3d points, for that matter.
 * @param array @arr1 The first point, expects an array of x, y, z
 * @param array @arr2 The second point, expects an array of x, y, z
 */
/*proc _3d_distance(array @arr1, array @arr2){
	return(
		floor(
			sqrt(
				  ((@arr2[0] - @arr1[0]) ** 2)
				+ ((@arr2[1] - @arr1[1]) ** 2)
				+ ((@arr2[2] - @arr1[2]) ** 2)
			)
		)
	);
}*/

/**
 * Given two blocks, iterates through all the blocks inside the cuboid, and calls the 
 * user defined closure on them. The used defined closure should accept 3 parameters,
 * the x, y, and z coordinates of the block.
 */
/*proc _iterate_cuboid(array @b1, array @b2, closure @callback){
	for(@x = min(@b1[0], @b2[0]), @x <= max(@b1[0], @b2[0]), @x++){
		for(@y = min(@b1[1], @b2[1]), @y <= max(@b1[1], @b2[1]), @y++){
			for(@z = min(@b1[2], @b2[2]), @z <= max(@b1[2], @b2[2]), @z++){
				execute(@x, @y, @z, @callback);
			}
		}
	}
}*/