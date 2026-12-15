' SpatialZone.vb

Imports System.Threading
Imports Current.PluginApi

Public Class SpatialZone

    ' Scrolling viewport. The zone wraps the WHOLE text once; FirstVisibleLine
    ' picks the document row drawn at the top. Scrolling redraws glyphs only -
    ' border, gutters, triangles and the AABB are untouched, so the frame cannot
    ' shift and no wrap runs.
    Private _documentLines As New List(Of String)
    Private _firstVisibleLine As Integer = 0
    Private _visibleLines As Integer = 0
    Private _layoutVersion As Long = 0
    Private _layoutLive As Boolean = False

    ' Read by the four write paths that would otherwise rebuild a corpse's
    ' objects into the SHARED structures 11001-11003, which stay live for every
    ' other zone. Reads are left open: a stale adapter answers with the emptied
    ' state, which is honest and harmless.
    Private _disposed As Boolean = False

    Public ReadOnly Property IsDisposed As Boolean
        Get
            Return _disposed
        End Get
    End Property

    Public ReadOnly Property LineCount As Integer
        Get
            Return _documentLines.Count
        End Get
    End Property

    Public ReadOnly Property VisibleLines As Integer
        Get
            Return _visibleLines
        End Get
    End Property

    ' Never negative: a document shorter than the window has a ceiling of 0.
    Public ReadOnly Property MaxFirstVisibleLine As Integer
        Get
            Return Math.Max(0, _documentLines.Count - _visibleLines)
        End Get
    End Property

    ' Interlocked because plugins read this from their own threads - the same
    ' idiom as CoordinateSystem.Version. 0 means no wrap has yet happened.
    Public ReadOnly Property LayoutVersion As Long
        Get
            Return Interlocked.Read(_layoutVersion)
        End Get
    End Property

    ' False when the zone has no valid rectangle. The numbers are then the last
    ' good ones, kept on purpose so a zone shown again keeps the man's seat.
    Public ReadOnly Property LayoutLive As Boolean
        Get
            Return _layoutLive
        End Get
    End Property

    ' Absolute document index. Out of range returns "".
    Public Function LineAt(index As Integer) As String
        If index < 0 OrElse index >= _documentLines.Count Then Return ""
        Return _documentLines(index)
    End Function

    ' Assigning draws. No wrap, no version bump, no event. Out of range clamps.
    Public Property FirstVisibleLine As Integer
        Get
            Return _firstVisibleLine
        End Get
        Set(value As Integer)
            Dim want = Math.Max(0, Math.Min(value, MaxFirstVisibleLine))
            If want = _firstVisibleLine Then Exit Property
            _firstVisibleLine = want
            If Not _layoutLive Then Exit Property
            RemoveObjectIdsFromStructure(fontStructureId, collectedFontObjectIds)
            collectedFontObjectIds.Clear()
            collectedFontPoints.Clear()
            DrawVisibleWindow()
        End Set
    End Property

    Public Sub ScrollBy(delta As Integer)
        FirstVisibleLine += delta
    End Sub

    Public Sub ScrollToEnd()
        FirstVisibleLine = MaxFirstVisibleLine
    End Sub

    ' Loaded once, not once per redraw. Scrolling redraws often, and the old
    ' code read the whole font folder on every one.
    ' Path comes from [Font] Path= in commands.ini; the default is the old
    ' hard-coded literal, so a host whose INI predates the section is unchanged.
    ' The folder check is new work: the path is user-editable now, so a typo
    ' must name itself rather than throw from deep inside the loader.
    Private Shared _fontCharMap As CharacterMap
    Private Shared Function GetFontCharMap() As CharacterMap
        If _fontCharMap Is Nothing Then
            ' Default is relative to the exe, so it holds on any machine and any
            ' platform - an absolute default only ever works on one box. Path.Combine
            ' picks the separator; never write one literally.
            Dim path = IniManager.GetSectionString("Font", "Path",
                                                   IO.Path.Combine("plugins", "Font5x7"))

            ' "Path=" with nothing after it is a found key, so the default does not
            ' apply. Left alone it resolves to BaseDirectory itself, which exists -
            ' and the loader then scans the exe folder and dies further downstream
            ' complaining about a missing Slash glyph. Refuse it here, where the
            ' message can name the cause.
            If String.IsNullOrWhiteSpace(path) Then
                Throw New IO.DirectoryNotFoundException(
                    "[Font] Path= in commands.ini is empty. Give it a folder, or remove the line to use the default.")
            End If

            ' %VARS% expand, and a relative path resolves against the exe folder
            ' where commands.ini itself lives - not the working directory, which is
            ' whatever the shell happened to be in. Both are no-ops on an absolute path.
            path = Environment.ExpandEnvironmentVariables(path)
            If Not IO.Path.IsPathRooted(path) Then path = IO.Path.Combine(AppContext.BaseDirectory, path)

            If Not IO.Directory.Exists(path) Then
                Throw New IO.DirectoryNotFoundException(
                    $"Font folder not found: '{path}'. Set [Font] Path= in commands.ini.")
            End If
            _fontCharMap = LoadCharacterMapFromFiles(path)
        End If
        Return _fontCharMap
    End Function

    Public Property BoundingBoxAABB As ((Integer, Integer, Integer), (Integer, Integer, Integer))
    Private _wrappedCharIndex As Dictionary(Of (Integer, Integer), Char)

    Public ReadOnly Property WrappedCharIndex As Dictionary(Of (Integer, Integer), Char)
        Get
            Return _wrappedCharIndex
        End Get
    End Property



    '–– at the top of your class, you already have these caches ––
    Private collectedOffPoints As New List(Of (Integer, Integer, Integer))
    Private collectedOffObjectIds As New List(Of Integer)

    ' Invert only the SECOND character cell (row 0, col 1).  
    ' Flips ColorOverride on pre-created objects, then clears the temp lists.

    Public Sub InvertColorsOn()
        ' 1) First revert any previous second‐cell inversion
        InvertColorsOff()

        ' 2) Identify the 2nd character's grid segment
        Dim seg = Me.FontSegmenter.GetSegment(0, 1)

        ' 3) Get that cell's OFF/ON pixel lists
        Dim cellData = Me.wholeZoneCellDict((seg.IndexRow, seg.IndexCol))
        Dim offPixels = cellData.Item1   ' background pixels
        Dim onPixels = cellData.Item2   ' character‐stroke pixels

        ' 4) Map (r,c) → world coords
        Dim grid = GetPanelGrid()
        Dim world As (Integer, Integer, Integer)

        ' 5) Override stroke (ON) pixels to black
        For Each rc In onPixels
            If grid.TryGetValue(rc, world) Then
                Dim idx = Me.collectedFontPoints.IndexOf(world)
                If idx >= 0 Then
                    Dim oid As Integer = Me.collectedFontObjectIds(idx)
                    Dim obj As MyObject = Nothing
                    objectDictionary.TryGetValue(oid, obj)
                    If obj IsNot Nothing Then obj.ColorOverride = ObjectColor.Black
                End If
            End If
        Next

        ' 6) Override background (OFF) pixels to yellow
        For Each rc In offPixels
            If grid.TryGetValue(rc, world) Then
                Dim idx = collectedOffPoints.IndexOf(world)
                If idx >= 0 Then
                    Dim oid As Integer = collectedOffObjectIds(idx)
                    Dim obj As MyObject = Nothing
                    objectDictionary.TryGetValue(oid, obj)
                    If obj IsNot Nothing Then obj.ColorOverride = ObjectColor.Yellow
                End If
            End If
        Next

        ' 7) Clear the temp caches so they don't accumulate
        collectedOffPoints.Clear()
        collectedOffObjectIds.Clear()
    End Sub

    ' Revert inversion on only the SECOND character cell (row 0, col 1).
    ' Clears any ColorOverride flags, then clears the temp lists.
    Public Sub InvertColorsOff()
        ' 1) Clear stroke‐pixel overrides on the 2nd character
        Dim seg = Me.FontSegmenter.GetSegment(0, 1)
        Dim onPixels = Me.wholeZoneCellDict((seg.IndexRow, seg.IndexCol)).Item2
        Dim grid = GetPanelGrid()
        Dim world As (Integer, Integer, Integer)

        For Each rc In onPixels
            If grid.TryGetValue(rc, world) Then
                Dim idx = Me.collectedFontPoints.IndexOf(world)
                If idx >= 0 Then
                    Dim oid As Integer = Me.collectedFontObjectIds(idx)
                    Dim obj As MyObject = Nothing
                    objectDictionary.TryGetValue(oid, obj)
                    If obj IsNot Nothing Then obj.ColorOverride = Nothing
                End If
            End If
        Next

        ' 2) Clear background‐pixel overrides
        For Each rc In Me.wholeZoneCellDict((seg.IndexRow, seg.IndexCol)).Item1
            If grid.TryGetValue(rc, world) Then
                Dim idx = collectedOffPoints.IndexOf(world)
                If idx >= 0 Then
                    Dim oid As Integer = collectedOffObjectIds(idx)
                    Dim obj As MyObject = Nothing
                    objectDictionary.TryGetValue(oid, obj)
                    If obj IsNot Nothing Then obj.ColorOverride = Nothing
                End If
            End If
        Next

        ' 3) Clear the temp caches so they don't accumulate
        collectedOffPoints.Clear()
        collectedOffObjectIds.Clear()
    End Sub
















    '=======================
    Public Sub SetGutterVisible(row As Integer, col As Integer, side As String, visible As Boolean)
        ' Its own door: this adds objects to shared structure 11002 without
        ' passing through UpdateMargins, so the guard there does not cover it.
        If _disposed Then Return
        Dim seg = Me.FontSegmenter.GetSegment(row, col)
        Dim above As List(Of (Integer, Integer)) = Nothing
        Dim below As List(Of (Integer, Integer)) = Nothing
        Dim left As List(Of (Integer, Integer)) = Nothing
        Dim right As List(Of (Integer, Integer)) = Nothing
        Me.FontSegmenter.GetSurroundingStrips(seg, above, below, left, right)
        Dim gutterCells As List(Of (Integer, Integer)) = Nothing
        Select Case side.ToLower()
            Case "above"
                gutterCells = above
            Case "below"
                gutterCells = below
            Case "left"
                gutterCells = left
            Case "right"
                gutterCells = right
            Case Else
                Throw New ArgumentException("Invalid side: must be 'above', 'below', 'left', or 'right'")
        End Select

        ' Choose the panel grid
        Dim panelGrid = GetPanelGrid()

        For Each cell In gutterCells
            If panelGrid.ContainsKey(cell) Then
                Dim xyz = panelGrid(cell)
                If visible Then
                    ' Add if not already present
                    If Not collectedGutterPoints.Contains((xyz.Item1, xyz.Item2, xyz.Item3)) Then
                        Dim objId As Integer = AddMyObjectToFactory(xyz.Item1, xyz.Item2, xyz.Item3, gutterStructureId)
                        collectedGutterPoints.Add((xyz.Item1, xyz.Item2, xyz.Item3))
                        collectedGutterObjectIds.Add(objId)
                    End If
                Else
                    ' Remove if present
                    If collectedGutterPoints.Contains((xyz.Item1, xyz.Item2, xyz.Item3)) Then
                        Dim idx = collectedGutterPoints.IndexOf((xyz.Item1, xyz.Item2, xyz.Item3))
                        If idx >= 0 Then
                            Dim objId = collectedGutterObjectIds(idx)
                            RemoveObjectIdsFromStructure(gutterStructureId, New List(Of Integer) From {objId})
                            collectedGutterObjectIds.RemoveAt(idx)
                            collectedGutterPoints.RemoveAt(idx)
                        End If
                    End If
                End If
            End If
        Next
    End Sub

    '=====================


    ' ------------------------------------------------------------------
    ' Helper: returns the correct panel‐grid for the current panelCommon
    ' ------------------------------------------------------------------
    Private Function GetPanelGrid() As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
        Select Case panelCommon
            Case PanelType.TopPanel
                Return panelData.TopPanelGrid
            Case PanelType.BottomPanel
                Return panelData.BottomPanelGrid
            Case PanelType.NorthPanel
                Return panelData.NorthPanelGrid
            Case PanelType.SouthPanel
                Return panelData.SouthPanelGrid
            Case PanelType.EastPanel
                Return panelData.EastPanelGrid
            Case PanelType.WestPanel
                Return panelData.WestPanelGrid
            Case Else
                Throw New InvalidOperationException(
                    $"Unknown panel type: {panelCommon}")
        End Select
    End Function














    '======================



    Public panelCommon As PanelType ' The panel this zone is mapped to (must be the same for all 4 margins)

    Private collisionTriangleSetId As Integer = 0
    Private topLeftCornerCartesian As (Integer, Integer, Integer)
    Private topRightCornerCartesian As (Integer, Integer, Integer)
    Private bottomLeftCornerCartesian As (Integer, Integer, Integer)
    Private bottomRightCornerCartesian As (Integer, Integer, Integer)

    ' The corners the standing triangles were built from. A separate copy is
    ' needed because MapAndObject overwrites the four fields above before it
    ' reaches UpdateCollisionTriangles.
    Private trianglesStanding As Boolean = False
    Private lastTriA, lastTriB, lastTriC, lastTriD As (Integer, Integer, Integer)

    Public Sub UpdateCollisionTriangles()
        Dim a = topLeftCornerCartesian
        Dim b = topRightCornerCartesian
        Dim c = bottomRightCornerCartesian
        Dim d = bottomLeftCornerCartesian

        ' Same rectangle, same triangles. A TEXT CHANGE arrives here with the
        ' corners unmoved, and rebuilding then bumps membershipVersion three
        ' times, forces the frame build to re-snapshot every triangle set, drops
        ' this set's sort score, and opens one frame of see-through - all to lay
        ' down identical geometry. Scrolling makes text changes frequent, so
        ' this guard now earns its keep several times a second.
        If trianglesStanding AndAlso a.Equals(lastTriA) AndAlso b.Equals(lastTriB) AndAlso
           c.Equals(lastTriC) AndAlso d.Equals(lastTriD) Then Return

        If collisionTriangleSetId > 0 Then
            RemoveAllTrianglesInSet(collisionTriangleSetId)
        End If
        If collisionTriangleSetId = 0 Then
            collisionTriangleSetId = GetNextUniqId()
        End If
        AddTriangle(a.Item1, a.Item2, a.Item3, b.Item1, b.Item2, b.Item3, c.Item1, c.Item2, c.Item3, collisionTriangleSetId)
        AddTriangle(a.Item1, a.Item2, a.Item3, c.Item1, c.Item2, c.Item3, d.Item1, d.Item2, d.Item3, collisionTriangleSetId)

        lastTriA = a : lastTriB = b : lastTriC = c : lastTriD = d
        trianglesStanding = True
    End Sub

    Public Sub RemoveCollisionTriangles()
        If collisionTriangleSetId > 0 Then
            RemoveAllTrianglesInSet(collisionTriangleSetId)
        End If
        ' Clear the flag, or a zone that goes invalid and returns to the SAME
        ' rectangle would match the remembered corners, skip the rebuild, and
        ' never regain its triangles. The set id is kept and reused.
        trianglesStanding = False
    End Sub


    ' Example usage, replacing old SwapMargenSet* methods:
    Sub SwapMargenSetNorth()
        UpdateMargins("NorthSetLeft", "NorthSetRight", "NorthSetTop", "NorthSetBottom")
    End Sub
    Sub SwapMargenSetEast()
        UpdateMargins("EastSetLeft", "EastSetRight", "EastSetTop", "EastSetBottom")
    End Sub
    Sub SwapMargenSetSouth()
        UpdateMargins("SouthSetLeft", "SouthSetRight", "SouthSetTop", "SouthSetBottom")
    End Sub
    Sub SwapMargenSetWest()
        UpdateMargins("WestSetLeft", "WestSetRight", "WestSetTop", "WestSetBottom")
    End Sub
    Sub SwapMargenSetTop()
        UpdateMargins("TopSetLeft", "TopSetRight", "TopSetTop", "TopSetBottom")
    End Sub
    Sub SwapMargenSetBottom()
        UpdateMargins("BottomSetLeft", "BottomSetRight", "BottomSetTop", "BottomSetBottom")
    End Sub

    ' Unified method to update margins and recalculate the zone
    Private leftColumnMarginId As String
    Private rightColumnMarginId As String
    Private topRowMarginId As String
    Private bottomRowMarginId As String

    ' Nothing when the margin is missing or of the wrong kind.
    Private Function MarginIndex(marginId As String, isColumn As Boolean) As Integer?
        Dim info = marginMgr.GetMarginInfo(marginId)
        If info Is Nothing Then Return Nothing
        Dim want = If(isColumn, MarginType.ColumnMargin, MarginType.RowMargin)
        If CType(info("Type"), MarginType) <> want Then Return Nothing
        Return CType(If(isColumn, info("Column"), info("Row")), Integer?)
    End Function

    ' OnMarginChanged walks a snapshot of spatialZoneDict taken BEFORE this zone
    ' left it, so the flag - not the removal - is what keeps the walk off a corpse.
    Public Function IsBoundToMargin(marginId As String) As Boolean
        If _disposed Then Return False
        Return marginId = leftColumnMarginId OrElse marginId = rightColumnMarginId OrElse
               marginId = topRowMarginId OrElse marginId = bottomRowMarginId
    End Function

    ' The margins moved beneath us: re-read the same ids and re-wrap.
    Public Sub RefreshLayout()
        If leftColumnMarginId Is Nothing Then Return
        UpdateMargins(leftColumnMarginId, rightColumnMarginId, topRowMarginId, bottomRowMarginId)
    End Sub

    ' No rectangle at all. Numbers and seat preserved, version NOT bumped: no
    ' wrap happened. Edge-triggered, so a margin nudged ten times over an
    ' already-invalid zone publishes once.
    Private Sub InvalidateLayout(reason As String)
        Dim wasLive = _layoutLive
        _layoutLive = False
        ' The box and the triangles are siblings - both describe where the zone
        ' physically is - so one cannot outlive the other. ComputeBoundingBoxAABB
        ' would read the corner fields, which still hold the LAST VALID
        ' rectangle, and the EventAggregator's 100ms poll would go on firing
        ' Enter, Leave and clicks at a rectangle nothing draws. That is the zone
        ' pool's hide state, so a hidden pooled zone was catching clicks at its
        ' last visible position for as long as it stayed hidden.
        BoundingBoxAABB = ((0, 0, 0), (0, 0, 0))
        RemoveCollisionTriangles()
        Console.WriteLine($"[SpatialZone] '{ID}' has no rectangle: {reason}")
        If wasLive Then PublishLayoutChanged()
    End Sub

    ' One publish path for life and death both.
    ' A LIVE zone retains, so a scrollbar(for example) loading later learns the standing
    ' layout at once. A DEAD zone retires its retained value instead: an
    ' obituary held for ever would be handed to a consumer who never knew the
    ' zone, and he has nothing sensible to do with it.
    Private Sub PublishLayoutChanged()
        Dim agg = PluginHub.Fetch(Of Object)("EventAggregator")
        If agg Is Nothing Then Return
        Dim payload = New With {
            .ZoneId = ID,
            .LayoutVersion = LayoutVersion,
            .LineCount = _documentLines.Count,
            .VisibleLines = _visibleLines,
            .MaxFirstVisibleLine = MaxFirstVisibleLine,
            .LayoutLive = _layoutLive,
            .Disposed = _disposed
        }
        If _disposed Then
            PluginHub.Exec(agg, "ClearSticky", HostEvents.ZoneLayoutTopic(ID))
            PluginHub.Exec(agg, "Publish", HostEvents.ZoneLayoutTopic(ID), payload)
        Else
            PluginHub.Exec(agg, "PublishSticky", HostEvents.ZoneLayoutTopic(ID), payload)
        End If
        PluginHub.Exec(agg, "Publish", HostEvents.SpatialZoneLayoutChanged, payload)
    End Sub
    ' THE FUNNEL. Text, RefreshLayout, ApplyMarginSet, SwitchToMarginSetA/B,
    ' SwapToAlternateMarginSet and AssignMarginSet all arrive here, so one guard
    ' closes every rebuild path. RefreshLayout needs no guard of its own.
    Public Sub UpdateMargins(leftId As String, rightId As String, topId As String, bottomId As String)
        If _disposed Then Return
        RemoveAllZoneObjects() '* instead use DisposeZone()   *** WIP
        leftColumnMarginId = leftId
        rightColumnMarginId = rightId
        topRowMarginId = topId
        bottomRowMarginId = bottomId

        ' Read all four before writing any.
        Dim l = MarginIndex(leftId, True), r = MarginIndex(rightId, True)
        Dim t = MarginIndex(topId, False), b = MarginIndex(bottomId, False)
        If Not (l.HasValue AndAlso r.HasValue AndAlso t.HasValue AndAlso b.HasValue) Then
            InvalidateLayout("a bound margin is missing, removed, or of the wrong kind")
            Return
        End If

        leftColumnIndex = l.Value
        rightColumnIndex = r.Value
        topRowIndex = t.Value
        bottomRowIndex = b.Value
        MapAndObject()
    End Sub

    ' Public property for IntelliSense/discoverability
    Public Property Text As String
        Get
            Return _text
        End Get
        Set(value As String)
            If _disposed Then
                Console.WriteLine($"[SpatialZone] '{ID}' is disposed; Text assignment refused.")
                Exit Property
            End If
            If _text <> value Then
                _text = value
                ' If margins are already set, redraw zone with new text
                If leftColumnMarginId IsNot Nothing AndAlso rightColumnMarginId IsNot Nothing AndAlso topRowMarginId IsNot Nothing AndAlso bottomRowMarginId IsNot Nothing Then
                    UpdateMargins(leftColumnMarginId, rightColumnMarginId, topRowMarginId, bottomRowMarginId)
                End If
            End If
        End Set
    End Property

    ' Create a SpatialZone by margin IDs (usually "1", "2", "3", "4" for left, right, top, bottom)
    Public Property ID As String
    ' Store the current text (use a private backing field)
    Private _text As String = ""
    Public Sub New(szId As String, mManager As Margins.MarginManager)
        ID = szId
        marginMgr = mManager

        'SwapMargenSetNorth() ' default position for meow
        AssignMarginSetA("DefaultTopSet")
        AssignMarginSetB("DefaultBottomSet")
        SwitchToMarginSetA()

        Dim sw As New Stopwatch()
        sw.Start()
        InitializeSortedSetIds()
        sw.Stop()
        Dim ticks As Long = sw.ElapsedTicks
        Dim nanosecondsPerTick As Double = (1000000000.0 / Stopwatch.Frequency)
        Dim elapsedNanoseconds As Double = ticks * nanosecondsPerTick
        Dim elapsedMilliseconds As Double = elapsedNanoseconds / 1000000.0
        'Console.WriteLine("InitializeSortedSetIds time: " & elapsedMilliseconds & " ms")
    End Sub

    Public ReadOnly borderStructureId As Integer = GetNextUniqId()
    Public ReadOnly gutterStructureId As Integer = GetNextUniqId()
    Public ReadOnly fontStructureId As Integer = GetNextUniqId()
    Public Sub SendBorderObjectsToFactory() ' When sending objects to the factory, record the returned object ID:
        For Each pt In collectedBorderPoints
            Dim objId As Integer = AddMyObjectToFactory(pt.Item1, pt.Item2, pt.Item3, borderStructureId)
            collectedBorderObjectIds.Add(objId)
        Next
    End Sub
    Public Sub SendGutterObjectsToFactory()
        For Each pt In collectedGutterPoints
            Dim objId As Integer = AddMyObjectToFactory(pt.Item1, pt.Item2, pt.Item3, gutterStructureId)
            collectedGutterObjectIds.Add(objId)
        Next
    End Sub
    Public Sub SendFontObjectsToFactory()
        For Each pt In collectedFontPoints
            Dim objId As Integer = AddMyObjectToFactory(pt.Item1, pt.Item2, pt.Item3, fontStructureId)
            collectedFontObjectIds.Add(objId)
        Next
    End Sub

    Public collectedBorderPoints As New List(Of (Integer, Integer, Integer)) ' before use
    Public collectedGutterPoints As New List(Of (Integer, Integer, Integer))
    Public collectedFontPoints As New List(Of (Integer, Integer, Integer))
    Public collectedBorderObjectIds As New List(Of Integer) ' after use
    Public collectedGutterObjectIds As New List(Of Integer)
    Public collectedFontObjectIds As New List(Of Integer)
    Public Sub RemoveAllZoneObjects()
        RemoveObjectIdsFromStructure(borderStructureId, collectedBorderObjectIds)
        RemoveObjectIdsFromStructure(gutterStructureId, collectedGutterObjectIds)
        RemoveObjectIdsFromStructure(fontStructureId, collectedFontObjectIds)
        collectedBorderObjectIds.Clear()
        collectedGutterObjectIds.Clear()
        collectedFontObjectIds.Clear()
        collectedBorderPoints.Clear()
        collectedGutterPoints.Clear()
        collectedFontPoints.Clear()
    End Sub





























    ' RemoveAllZoneObjects prunes by object id so only this zone's own objects go.
    ' structureDrawState is left ALONE for the same reason -
    ' taking 11003 out of it would blind every other zone's text.
    '
    ' Idempotent by the first line, which also covers the case that matters:
    ' disposal from inside a handler of this zone's own death notice.
    ' _disposed FIRST, before any teardown, because OnMarginChanged walks a
    ' snapshot of spatialZoneDict taken before this zone left it.
    Public Sub DisposeZone()
        If _disposed Then Return
        _disposed = True

        RemoveAllZoneObjects()
        RemoveObjectsByStructureId(borderStructureId)
        RemoveObjectsByStructureId(gutterStructureId)
        RemoveObjectsByStructureId(fontStructureId)
        RemoveCollisionTriangles()  ' this zone's own triangle set; ids are never reused

        ' The document is the largest thing a zone holds - one _wrappedCharIndex
        ' entry per character of the whole text. Empty collections, never
        ' Nothing: a plugin holding a stale adapter enumerates nothing rather
        ' than catching a NullReferenceException.
        _documentLines = New List(Of String)
        _wrappedCharIndex = New Dictionary(Of (Integer, Integer), Char)()
        WrappedTextQueue = New Queue(Of String)()
        wholeZoneCellDict = New Dictionary(Of (Integer, Integer), (List(Of (Integer, Integer)), List(Of (Integer, Integer))))
        FontSegmenter = Nothing     ' safe: its only readers sit behind _visibleLines <= 0
        _text = ""
        _visibleLines = 0
        _firstVisibleLine = 0
        _layoutLive = False

        ' A zone registered with RegisterZoneForMouseEvents is polled every
        ' 100ms against this box. Left at its last value it would go on firing
        ' Enter and Leave from a rectangle nobody draws. A point at the world
        ' origin can only be hit by a ray passing exactly through it.
        BoundingBoxAABB = ((0, 0, 0), (0, 0, 0))

        ' Out of the registry BEFORE the notice, so a subscriber who reacts by
        ' calling GetSpatialZone is told the truth: Nothing.
        spatialZoneDict.TryRemove(ID, Nothing)

        ' Disposal is not a wrap: LayoutVersion is NOT bumped, and the payload
        ' carries the last real one.
        PublishLayoutChanged()
        Console.WriteLine($"[SpatialZone] '{ID}' disposed.")
    End Sub


















    Public Property FontSegmenter As GridFontSegmenter ' FontSegmenter provides layout for maximal 5x7 cells in this zone
    Public WrappedTextQueue As Queue(Of String)
    Public wholeZoneCellDict As Dictionary(Of (Integer, Integer), (List(Of (Integer, Integer)), List(Of (Integer, Integer))))
    ' Wrap the whole text, then draw the window.
    Public Sub ProduceFontInGrid()
        Dim segCols = FontSegmenter.SegmentColumns
        Dim segRows = FontSegmenter.SegmentRows
        _visibleLines = Math.Max(0, segRows)
        _documentLines = New List(Of String)

        ' Split unchanged: vbCrLf first so CRLF is one break, None so blank
        ' entries survive. Only the empty string is answered here - "".Split
        ' yields one entry and the wrapper returns a blank row, but an empty
        ' document must count 0 lines.
        Dim src = If(_text, "")
        If src.Length > 0 AndAlso segCols >= 1 AndAlso segRows >= 1 Then
            Dim inputLines = src.Split({vbCrLf, vbLf, vbCr}, StringSplitOptions.None).ToList()
            _documentLines.AddRange(WordWrapToQueue(inputLines, segCols, segRows))
        End If

        ' Clamp to the new foot, never reset to 0.
        _firstVisibleLine = Math.Min(_firstVisibleLine, MaxFirstVisibleLine)

        ' Absolute over the whole document, not the window. A blank row adds no
        ' entry but still advances r, so blank lines hold their place.
        _wrappedCharIndex = New Dictionary(Of (Integer, Integer), Char)()
        For r = 0 To _documentLines.Count - 1
            Dim line = _documentLines(r)
            For c = 0 To line.Length - 1
                _wrappedCharIndex((r, c)) = line(c)
            Next
        Next

        WrappedTextQueue = New Queue(Of String)(_documentLines)
        _layoutLive = True
        Interlocked.Increment(_layoutVersion)
        DrawVisibleWindow()
    End Sub

    ' The only caller of SendFontObjectsToFactory.
    Private Sub DrawVisibleWindow()
        If _visibleLines <= 0 Then Return
        wholeZoneCellDict = BuildZoneFontPixelDictionary(Me, GetFontCharMap(), _documentLines, _firstVisibleLine)
        Dim grid = GetPanelGrid()
        For Each cellKey In wholeZoneCellDict.Keys
            For Each rc In wholeZoneCellDict(cellKey).Item2
                Dim xyz As (Integer, Integer, Integer)
                If grid.TryGetValue(rc, xyz) Then collectedFontPoints.Add(xyz)
            Next
        Next
        SendFontObjectsToFactory()
    End Sub

    ' Valid rectangle, no room for one glyph cell. A completed pass, so the
    ' version bumps: the numbers must not describe a layout that is gone.
    Private Sub ClearLayout()
        _documentLines = New List(Of String)
        _wrappedCharIndex = New Dictionary(Of (Integer, Integer), Char)()
        WrappedTextQueue = New Queue(Of String)()
        _visibleLines = 0
        _firstVisibleLine = 0
        _layoutLive = False
        Interlocked.Increment(_layoutVersion)
    End Sub


    ' The four margin indices (column or row numbers) defining the rectangle within the panel.
    Private leftColumnIndex As Integer
    Private rightColumnIndex As Integer
    Private topRowIndex As Integer
    Private bottomRowIndex As Integer
    Public ReadOnly Property LeftColumn As Integer    ' Expose zone's bounds for use by GridFontSegmenter and others
        Get
            Return leftColumnIndex
        End Get
    End Property
    Public ReadOnly Property RightColumn As Integer
        Get
            Return rightColumnIndex
        End Get
    End Property
    Public ReadOnly Property TopRow As Integer
        Get
            Return topRowIndex
        End Get
    End Property
    Public ReadOnly Property BottomRow As Integer
        Get
            Return bottomRowIndex
        End Get
    End Property

    ' Helper: Return a list of points (row, col) between two corners (exclusive), horizontal or vertical only.
    Private Function GetPointsBetween(startPt As (Integer, Integer), endPt As (Integer, Integer)) As List(Of (Integer, Integer))
        Dim points As New List(Of (Integer, Integer))()
        If startPt.Item2 = endPt.Item2 Then
            Dim col = startPt.Item2
            Dim rowStart = Math.Min(startPt.Item1, endPt.Item1) + 1
            Dim rowEnd = Math.Max(startPt.Item1, endPt.Item1) - 1
            For row = rowStart To rowEnd
                points.Add((row, col))
            Next
        ElseIf startPt.Item1 = endPt.Item1 Then
            Dim row = startPt.Item1
            Dim colStart = Math.Min(startPt.Item2, endPt.Item2) + 1
            Dim colEnd = Math.Max(startPt.Item2, endPt.Item2) - 1
            For col = colStart To colEnd
                points.Add((row, col))
            Next
        End If
        Return points
    End Function

    ' Checks that margins are in the correct order and all on the same panel.
    Function mapCheck() As Boolean
        Dim isLeftLT_RIght As Boolean = Me.leftColumnIndex < Me.rightColumnIndex
        Dim isTopLT_Bottom As Boolean = Me.topRowIndex < Me.bottomRowIndex
        'Console.WriteLine($"Is left < right? {isLeftLT_RIght}")
        'Console.WriteLine($"Is top < bottom? {isTopLT_Bottom}")

        Dim result As Boolean = False

        If isLeftLT_RIght AndAlso isTopLT_Bottom Then
            'Console.WriteLine("Both left < right AND top < bottom.  -PASS")

            Dim panelOfLeftMargin As PanelType = marginMgr.GetMarginInfo(leftColumnMarginId)("Panel")
            Dim panelOfRightMargin As PanelType = marginMgr.GetMarginInfo(rightColumnMarginId)("Panel")
            Dim panelOfTopMargin As PanelType = marginMgr.GetMarginInfo(topRowMarginId)("Panel")
            Dim panelOfBottomMargin As PanelType = marginMgr.GetMarginInfo(bottomRowMarginId)("Panel")

            Dim allOnSamePanel As Boolean = panelOfLeftMargin = panelOfRightMargin AndAlso panelOfLeftMargin = panelOfTopMargin AndAlso panelOfLeftMargin = panelOfBottomMargin

            If allOnSamePanel Then
                panelCommon = panelOfLeftMargin
                'Console.WriteLine($"All sides are on panel: {panelCommon}")
                result = True
            End If
        ElseIf isLeftLT_RIght Then
            'Console.WriteLine("Only left < right.  -NO PASS")
        ElseIf isTopLT_Bottom Then
            'Console.WriteLine("Only top < bottom.  -NO PASS")
        Else
            'Console.WriteLine("Neither left < right nor top < bottom.  -NO PASS")
        End If

        Return result
    End Function

    ' Rectangle corners in (row, col) notation (panel grid indices)
    Private topLeftCorner As (Integer, Integer)
    Private bottomLeftCorner As (Integer, Integer)
    Private topRightCorner As (Integer, Integer)
    Private bottomRightCorner As (Integer, Integer)
    ' Lists of points along each border (excluding the corners themselves)
    Private borderLeftPoints As List(Of (Integer, Integer))
    Private borderRightPoints As List(Of (Integer, Integer))
    Private borderTopPoints As List(Of (Integer, Integer))
    Private borderBottomPoints As List(Of (Integer, Integer))
    Sub MapAndObject() ' Maps the corners and borders of the zone to 3D coordinates and adds objects for visualization.  
        If Not mapCheck() Then
            ' Left past right, top past bottom, or four sides on different
            ' panels - the last being what a MarginJump across panels produces.
            InvalidateLayout("margins out of order, or spanning more than one panel")
            Return
        End If

        ' Assign corners (row, col)
        topLeftCorner = (topRowIndex, leftColumnIndex)
        bottomLeftCorner = (bottomRowIndex, leftColumnIndex)
        topRightCorner = (topRowIndex, rightColumnIndex)
        bottomRightCorner = (bottomRowIndex, rightColumnIndex)
        'Console.WriteLine($"TopLeft: {topLeftCorner}, BottomLeft: {bottomLeftCorner}, TopRight: {topRightCorner}, BottomRight: {bottomRightCorner}")

        ' --- First refactoring: get the panel‐grid once for all corner lookups ---
        Dim grid = GetPanelGrid()
        topLeftCornerCartesian = grid(topLeftCorner)
        topRightCornerCartesian = grid(topRightCorner)
        bottomLeftCornerCartesian = grid(bottomLeftCorner)
        bottomRightCornerCartesian = grid(bottomRightCorner)

        collectedBorderPoints.Add((topLeftCornerCartesian.Item1, topLeftCornerCartesian.Item2, topLeftCornerCartesian.Item3))
        collectedBorderPoints.Add((topRightCornerCartesian.Item1, topRightCornerCartesian.Item2, topRightCornerCartesian.Item3))
        collectedBorderPoints.Add((bottomLeftCornerCartesian.Item1, bottomLeftCornerCartesian.Item2, bottomLeftCornerCartesian.Item3))
        collectedBorderPoints.Add((bottomRightCornerCartesian.Item1, bottomRightCornerCartesian.Item2, bottomRightCornerCartesian.Item3))

        ' Build border point lists (excluding corners)
        borderLeftPoints = GetPointsBetween(topLeftCorner, bottomLeftCorner)
        borderRightPoints = GetPointsBetween(topRightCorner, bottomRightCorner)
        borderTopPoints = GetPointsBetween(topLeftCorner, topRightCorner)
        borderBottomPoints = GetPointsBetween(bottomLeftCorner, bottomRightCorner)

        Dim borderLists As List(Of List(Of (Integer, Integer))) = New List(Of List(Of (Integer, Integer))) From {
            borderLeftPoints, borderRightPoints, borderTopPoints, borderBottomPoints
        }

        ' --- Reuse the same grid for all border points ---
        For Each border In borderLists
            For Each pt In border
                Dim xyz = grid(pt)
                ' AddMyObjectToFactory(xyz.Item1, xyz.Item2, xyz.Item3)
                collectedBorderPoints.Add((xyz.Item1, xyz.Item2, xyz.Item3))
            Next
        Next

        ' Ensure FontSegmenter is instantiated ONCE, here in MapAndObject:
        FontSegmenter = New GridFontSegmenter(Me)

        ' Check if space is available for at least one full font segment + its gutters
        Dim segCols As Integer = FontSegmenter.SegmentColumns
        Dim segRows As Integer = FontSegmenter.SegmentRows
        Dim segmenterHasSpace As Boolean = (segCols >= 1 AndAlso segRows >= 1)
        Dim reqWidth As Integer = GridFontSegmenter.SegmentWidth + 2 * GridFontSegmenter.Strip
        Dim reqHeight As Integer = GridFontSegmenter.SegmentHeight + 2 * GridFontSegmenter.Strip
        Dim actualWidth As Integer = rightColumnIndex - leftColumnIndex + 1
        Dim actualHeight As Integer = bottomRowIndex - topRowIndex + 1
        Dim fitsGutteredCell As Boolean = (actualWidth >= reqWidth AndAlso actualHeight >= reqHeight)

        'Console.WriteLine($"Zone size: {actualWidth}x{actualHeight}, required for 1 cell+gutters: {reqWidth}x{reqHeight}")
        'Console.WriteLine($"Segment columns: {segCols}, Segment rows: {segRows}, segmenterHasSpace: {segmenterHasSpace}, fitsGutteredCell: {fitsGutteredCell}")

        If segmenterHasSpace AndAlso fitsGutteredCell Then
            'Console.WriteLine("Drawing font and gutters.")
            ProduceFontInGrid()   ' wraps AND sends the glyphs
            'AddAllGuttersToFactory()
        Else
            ClearLayout()
            Console.WriteLine("Zone too small for font segment and gutters; only drawing border.") 'what if we are *fullscreen mode*?   (Done)
        End If

        SendBorderObjectsToFactory()
        UpdateCollisionTriangles()

        BoundingBoxAABB = ComputeBoundingBoxAABB()

        ' Last statement: everything above is settled, so a subscriber reading
        ' this zone from inside the call sees the layout the payload describes.
        PublishLayoutChanged()
    End Sub
    Private Function ComputeBoundingBoxAABB() As ((Integer, Integer, Integer), (Integer, Integer, Integer))
        Dim xs = {topLeftCornerCartesian.Item1, topRightCornerCartesian.Item1, bottomRightCornerCartesian.Item1, bottomLeftCornerCartesian.Item1}
        Dim ys = {topLeftCornerCartesian.Item2, topRightCornerCartesian.Item2, bottomRightCornerCartesian.Item2, bottomLeftCornerCartesian.Item2}
        Dim zs = {topLeftCornerCartesian.Item3, topRightCornerCartesian.Item3, bottomRightCornerCartesian.Item3, bottomLeftCornerCartesian.Item3}
        Return ((xs.Min, ys.Min, zs.Min), (xs.Max, ys.Max, zs.Max))
    End Function

    Private Sub AddAllGuttersToFactory()      ' try not to do this. increases per-frame processing by alot (potentialy).
        ' Loop through all 5x7 segments within this zone
        Dim grid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer)) = GetPanelGrid()

        For Each seg In FontSegmenter.AllSegments()
            ' Initialize ByRef variables to Nothing before calling GetSurroundingStrips
            Dim above As List(Of (Integer, Integer)) = Nothing
            Dim below As List(Of (Integer, Integer)) = Nothing
            Dim left As List(Of (Integer, Integer)) = Nothing
            Dim right As List(Of (Integer, Integer)) = Nothing
            FontSegmenter.GetSurroundingStrips(seg, above, below, left, right)

            ' Helper function to map (row, col) to (x, y, z) and add to factory
            Dim addGutterCells As Action(Of List(Of (Integer, Integer))) =
            Sub(cells)
                For Each cell In cells
                    Dim xyz As (Integer, Integer, Integer) = grid(cell)
                    'AddMyObjectToFactory(xyz.Item1, xyz.Item2, xyz.Item3)
                    collectedGutterPoints.Add((xyz.Item1, xyz.Item2, xyz.Item3))
                Next
            End Sub

            ' Process each gutter
            addGutterCells(above)
            addGutterCells(below)
            addGutterCells(left)
            addGutterCells(right)
        Next

        SendGutterObjectsToFactory()
    End Sub



















    ' Two named slots, A and B, that hold margin set names.
    Private marginSetAName As String = Nothing
    Private marginSetBName As String = Nothing

    ' Tracks which slot is currently active/displayed. Valid values: "A", "B", or Nothing.
    Private currentMarginSlot As String = Nothing

    ' ===========================
    '  Core helpers
    ' ===========================

    ' Internal helper: validates a set exists and returns its dict.
    Private Function GetValidatedMarginSet(setName As String) As Dictionary(Of String, String)
        Dim setDict = marginMgr.GetMarginSet(setName)
        If setDict Is Nothing Then
            Throw New Exception("Margin set not found: " & setName)
        End If
        Return setDict
    End Function

    ' Internal helper: apply by margin-set name (no slot semantics here).
    Private Sub ApplyMarginSet(setName As String)
        Dim setDict = GetValidatedMarginSet(setName)
        Me.UpdateMargins(
            setDict("LeftColumn"),
            setDict("RightColumn"),
            setDict("TopRow"),
            setDict("BottomRow")
        )
    End Sub

    ' ===========================
    '  Public slot assignment
    ' ===========================

    ' Assigns a margin set to slot A, optionally makes it the active slot immediately.
    Public Sub AssignMarginSetA(setName As String, Optional makeActive As Boolean = False)
        GetValidatedMarginSet(setName) ' throws if not found
        marginSetAName = setName
        If makeActive Then
            SwitchToMarginSetA()
        End If
    End Sub

    ' Assigns a margin set to slot B, optionally makes it the active slot immediately.
    Public Sub AssignMarginSetB(setName As String, Optional makeActive As Boolean = False)
        GetValidatedMarginSet(setName) ' throws if not found
        marginSetBName = setName
        If makeActive Then
            SwitchToMarginSetB()
        End If
    End Sub

    ' ===========================
    '  Public slot switching
    ' ===========================

    ' Force switch to slot A, regardless of which slot is currently active.
    Public Sub SwitchToMarginSetA()
        If String.IsNullOrEmpty(marginSetAName) Then
            Throw New InvalidOperationException("Margin Set A is not assigned for zone " & ID)
        End If
        ApplyMarginSet(marginSetAName)
        currentMarginSlot = "A"
    End Sub

    ' Force switch to slot B, regardless of which slot is currently active.
    Public Sub SwitchToMarginSetB()
        If String.IsNullOrEmpty(marginSetBName) Then
            Throw New InvalidOperationException("Margin Set B is not assigned for zone " & ID)
        End If
        ApplyMarginSet(marginSetBName)
        currentMarginSlot = "B"
    End Sub

    ' Legacy-named but now strictly A/B-based: swap between slot A and B.
    ' If current slot is A, swap to B; if B, swap to A.
    ' If no current slot but both A and B exist, default to A.
    Public Sub SwapToAlternateMarginSet()
        ' If either A or B is missing, there's nothing sensible to swap.
        If String.IsNullOrEmpty(marginSetAName) OrElse String.IsNullOrEmpty(marginSetBName) Then
            Exit Sub
        End If

        Select Case currentMarginSlot
            Case "A"
                SwitchToMarginSetB()
            Case "B"
                SwitchToMarginSetA()
            Case Else
                ' No active slot yet; default to A
                SwitchToMarginSetA()
        End Select
    End Sub

    ' Direct assignment by name (kept as an internal convenience API if you still want it).
    ' If this name equals A or B, we switch to that slot; otherwise we just apply it and clear slot tracking.
    Public Sub AssignMarginSet(setName As String)
        Dim setDict = GetValidatedMarginSet(setName)
        Me.UpdateMargins(
            setDict("LeftColumn"),
            setDict("RightColumn"),
            setDict("TopRow"),
            setDict("BottomRow")
        )

        ' Update currentMarginSlot if it matches A/B.
        If marginSetAName IsNot Nothing AndAlso String.Equals(marginSetAName, setName, StringComparison.OrdinalIgnoreCase) Then
            currentMarginSlot = "A"
        ElseIf marginSetBName IsNot Nothing AndAlso String.Equals(marginSetBName, setName, StringComparison.OrdinalIgnoreCase) Then
            currentMarginSlot = "B"
        Else
            currentMarginSlot = Nothing
        End If
    End Sub

    ' Returns the name of the currently active slot's margin set, or Nothing.
    Public Function GetAssignedMarginSetName() As String
        Select Case currentMarginSlot
            Case "A"
                Return marginSetAName
            Case "B"
                Return marginSetBName
            Case Else
                Return Nothing
        End Select
    End Function

    ' Expose a list of all available sets (delegates to margin manager)
    Public Function ListAvailableMarginSets() As List(Of String)
        Return marginMgr.GetAllMarginSetNames()
    End Function





End Class

' GridFontSegmenter lays out maximal 5x7 cells (plus 1 cell gutter around and between) within a SpatialZone.
' Each segment is a 5x7 cell; use AllSegments to enumerate, GetSegment for bounds, and GetSurroundingStrips for gutter cells.
Public Class GridFontSegmenter
    Public Structure Segment
        Public IndexRow As Integer
        Public IndexCol As Integer
        Public StartRow As Integer
        Public StartCol As Integer
        Public EndRow As Integer
        Public EndCol As Integer
    End Structure

    Private ReadOnly zone As SpatialZone
    Private ReadOnly innerLeft As Integer
    Private ReadOnly innerRight As Integer
    Private ReadOnly innerTop As Integer
    Private ReadOnly innerBottom As Integer
    Private ReadOnly segmentColsCount As Integer
    Private ReadOnly segmentRowsCount As Integer
    Private ReadOnly nCols As Integer
    Private ReadOnly nRows As Integer

    ' Each segment is 5 wide, 7 tall, and surrounded by a 1-cell gutter (gap/strip)
    Public Const SegmentWidth As Integer = 5
    Public Const SegmentHeight As Integer = 7
    Public Const Strip As Integer = 1

    ' Create a font grid for the given SpatialZone
    Public Sub New(sz As SpatialZone, Optional fullscreenMode As Boolean = False)
        zone = sz
        If fullscreenMode Then
            innerLeft = sz.LeftColumn
            innerRight = sz.RightColumn
            innerTop = sz.TopRow
            innerBottom = sz.BottomRow
        Else
            innerLeft = sz.LeftColumn + 1
            innerRight = sz.RightColumn - 1
            innerTop = sz.TopRow + 1
            innerBottom = sz.BottomRow - 1
        End If

        segmentColsCount = ComputeSegmentCount(innerLeft, innerRight, SegmentWidth)
        segmentRowsCount = ComputeSegmentCount(innerTop, innerBottom, SegmentHeight)
        nCols = (Strip) + segmentColsCount * (SegmentWidth + Strip)
        nRows = (Strip) + segmentRowsCount * (SegmentHeight + Strip)
    End Sub

    ' Compute how many segments fit with border gutter and gutter between
    Private Function ComputeSegmentCount(side1 As Integer, side2 As Integer, segLen As Integer) As Integer
        ' Calculate the number of usable cells between side1 and side2,
        ' including both endpoints (e.g., if side1=2 and side2=5, length=4: columns 2,3,4,5).
        Dim length As Integer = side2 - side1 + 1

        ' Subtract the width of a gutter (Strip) from the total length,
        ' then divide by (segment width + gutter width) to get the number of full segments that fit.
        ' This ensures gutters and segments are fully within the available area, not overlapping borders.
        Return Math.Floor((length - Strip) / (segLen + Strip))
    End Function


    ' Number of segments horizontally
    Public ReadOnly Property SegmentColumns As Integer
        Get
            Return segmentColsCount
        End Get
    End Property

    ' Number of segments vertically
    Public ReadOnly Property SegmentRows As Integer
        Get
            Return segmentRowsCount
        End Get
    End Property

    ' Get a segment's bounds by row and column index
    Public Function GetSegment(rowIndex As Integer, colIndex As Integer) As Segment
        If rowIndex < 0 Or rowIndex >= segmentRowsCount Then Throw New ArgumentOutOfRangeException(NameOf(rowIndex))
        If colIndex < 0 Or colIndex >= segmentColsCount Then Throw New ArgumentOutOfRangeException(NameOf(colIndex))
        Dim startRow As Integer = innerTop + Strip + rowIndex * (SegmentHeight + Strip)
        Dim startCol As Integer = innerLeft + Strip + colIndex * (SegmentWidth + Strip)
        Dim endRow As Integer = startRow + SegmentHeight - 1
        Dim endCol As Integer = startCol + SegmentWidth - 1
        Return New Segment With {
            .IndexRow = rowIndex,
            .IndexCol = colIndex,
            .StartRow = startRow,
            .StartCol = startCol,
            .EndRow = endRow,
            .EndCol = endCol
        }
    End Function

    ' Enumerate all segments, left-to-right then top-to-bottom
    Public Iterator Function AllSegments() As IEnumerable(Of Segment)
        For row = 0 To segmentRowsCount - 1
            For col = 0 To segmentColsCount - 1
                Yield GetSegment(row, col)
            Next
        Next
    End Function

    ' Given a segment, get the points of the 4 surrounding gutters/strips (above, below, left, right)
    Public Sub GetSurroundingStrips(seg As Segment, ByRef above As List(Of (Integer, Integer)), ByRef below As List(Of (Integer, Integer)), ByRef left As List(Of (Integer, Integer)), ByRef right As List(Of (Integer, Integer)))
        above = New List(Of (Integer, Integer))
        below = New List(Of (Integer, Integer))
        left = New List(Of (Integer, Integer))
        right = New List(Of (Integer, Integer))
        Dim aboveRow = seg.StartRow - 1
        For c = seg.StartCol - 1 To seg.EndCol + 1
            above.Add((aboveRow, c))
        Next
        Dim belowRow = seg.EndRow + 1
        For c = seg.StartCol - 1 To seg.EndCol + 1
            below.Add((belowRow, c))
        Next
        Dim leftCol = seg.StartCol - 1
        For r = seg.StartRow - 1 To seg.EndRow + 1
            left.Add((r, leftCol))
        Next
        Dim rightCol = seg.EndCol + 1
        For r = seg.StartRow - 1 To seg.EndRow + 1
            right.Add((r, rightCol))
        Next
    End Sub

    ' True if (r,c) is inside the region covered by the font grid segments (not including margins/gutters)
    Public Function IsPointInGrid(r As Integer, c As Integer) As Boolean
        Return r >= innerTop + 1 AndAlso r < innerTop + nRows AndAlso c >= innerLeft + 1 AndAlso c < innerLeft + nCols
    End Function

    ' Returns any leftover area at the bottom/right of the zone that is not covered by segments
    Public Function GetUnusedArea() As (startRow As Integer, startCol As Integer, endRow As Integer, endCol As Integer)
        Dim usedEndRow = innerTop + nRows - 1
        Dim usedEndCol = innerLeft + nCols - 1
        Return (usedEndRow + 1, usedEndCol + 1, innerBottom - 1, innerRight - 1)
    End Function







































End Class ' maybe have spatial zone after map and object, update this info in a spatial zone class variable for API reading

' Usage Example:
' Dim zone As New SpatialZone("Zone1", marginMgr)     ' Use margin IDs 1,2,3,4 in marginMgr
' For Each seg In zone.FontSegmenter.AllSegments()    ' Enumerate all 5x7 segments in the zone
'     ' seg.StartRow, seg.StartCol, seg.EndRow, seg.EndCol define the bounds of the segment
'     ' zone.FontSegmenter.GetSurroundingStrips(seg, ...) gives the gutter cells around it
' Nex