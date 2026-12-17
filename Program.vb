' Program.vb

Imports System.Collections.Concurrent
Imports System.Collections.Immutable
Imports System.IO
Imports System.IO.Compression
Imports System.Net
Imports System.Numerics
Imports System.Text
Imports System.Text.Json
Imports System.Threading
Imports Current.PluginApi ' Namespace from your DLL




Public Structure IntersectionHistory
    Public Current As (Double, Double, Double)
    Public Previous As (Double, Double, Double)

    Public Sub New(current As (Double, Double, Double), previous As (Double, Double, Double))
        Me.Current = current
        Me.Previous = previous
    End Sub
End Structure





Public Module Module1

























    ' Active UCS instance — default centers on holodeck — 
    Public CurrentUCS As New CoordinateSystem()

    ' Auto-align UCS origin to holodeck center — 
    Public Sub InitializeDefaultUCS()
        Dim c = panelData.Center
        CurrentUCS.SetTransform((CDbl(c.Item1), CDbl(c.Item2), CDbl(c.Item3)), Quaternion.Identity)
    End Sub

    ' Swap to custom UCS at runtime — 
    Public Sub SetUCS(origin As (Double, Double, Double), rotation As Quaternion)
        CurrentUCS.SetTransform(origin, rotation)
    End Sub

    ' Reset UCS to holodeck-centered default — 
    Public Sub ResetUCSToDefault()
        InitializeDefaultUCS()
    End Sub


























    ' ═══════════════════════════════════════════════════════════════════════════
    ' MODULE STATE — matches original order
    ' ═══════════════════════════════════════════════════════════════════════════

    Private requiredStationaryFrames As Integer = IniManager.GetSectionInt("Tuning", "RequiredStationaryFrames", 5)
    'Private requiredStationaryFrames As Integer = 5 ' <--- Set to whatever you like
    Private stationaryFrameCount As Integer = 0
    Private lastInputCoordinates As (Integer, Integer, Integer) = (-250, 155, -78)
    Private lastRawInputCoordinates As (Integer, Integer, Integer) = (-250, 155, -78)

    Public userCoordinates As (Integer, Integer, Integer) = (-250, 155, -78) '(-250, 155, -78)    -250    73  -78 
    Public observedLocation As String = "-370,73,-200"

    ' Concurrent because OnMarginChanged below walks this while a plugin thread
    ' may be creating a zone. A plain Dictionary tears its bucket table under
    ' that race; it does not merely serve stale data.
    Public spatialZoneDict As New ConcurrentDictionary(Of String, SpatialZone)


    Public panelData As New PanelDataManager
    Public marginMgr As New Margins.MarginManager()

    ' A margin's position is read on demand and never pushed, so a margin that
    ' moves leaves every zone bound to it holding a stale rectangle. No reverse
    ' index: zones are few, a margin move is already an expensive recalculation,
    ' and an index would be a second ledger to keep true. No zone subscription
    ' either: a .NET event holds handlers strongly and would keep a zone alive.
    '
    ' ThreadStatic because this stops RE-ENTRY on the SAME thread. A shared flag
    ' would let thread A's refresh block thread B's legitimate one.
    <ThreadStatic> Private inMarginRefresh As Boolean

    Private Sub OnMarginChanged(marginId As String)
        If inMarginRefresh Then
            Console.WriteLine($"[Module1] Margin '{marginId}' moved inside a zone refresh; not recursing.")
            Return
        End If
        inMarginRefresh = True
        Try
            ' .Values on a ConcurrentDictionary is already a snapshot.
            For Each zone In spatialZoneDict.Values
                If zone.IsBoundToMargin(marginId) Then zone.RefreshLayout()
            Next
        Finally
            inMarginRefresh = False
        End Try
    End Sub












    ' CAD gaze ray channel — raw strings from script, WCS doubles after parse.
    Public gazeEyeStr As String = ""
    Public gazeDirStr As String = ""
    Public gazeValidStr As String = "false"

    ' Immutable snapshot published as one reference for safe cross-thread read.
    Public Class GazeRay
        Public ReadOnly Eye As (Double, Double, Double)
        Public ReadOnly Dir As (Double, Double, Double)
        Public ReadOnly Valid As Boolean
        Public Sub New(eye As (Double, Double, Double), dir As (Double, Double, Double), valid As Boolean)
            Me.Eye = eye
            Me.Dir = dir
            Me.Valid = valid
        End Sub
    End Class

    Private _gazeRay As GazeRay = New GazeRay((0, 0, 0), (0, 0, -1), False)
    Public Property CurrentGazeRay As GazeRay
        Get
            Return Volatile.Read(_gazeRay)
        End Get
        Set(value As GazeRay)
            Volatile.Write(_gazeRay, value)
        End Set
    End Property


    ' *

    ' Parse the script's WCS gaze strings into a GazeRay and publish atomically.
    ' Malformed or gazeValid<>"true" publishes Valid=False -> CursorManager holds last.
    Private Sub UpdateGazeRay()
        Dim eye As (Double, Double, Double)
        Dim dir As (Double, Double, Double)
        If gazeValidStr <> "true" OrElse Not TryParseTriple(gazeEyeStr, eye) OrElse Not TryParseTriple(gazeDirStr, dir) Then
            CurrentGazeRay = New GazeRay((0, 0, 0), (0, 0, -1), False)
            Return
        End If
        CurrentGazeRay = New GazeRay(eye, dir, True)
    End Sub

    Private Function TryParseTriple(s As String, ByRef result As (Double, Double, Double)) As Boolean
        result = (0, 0, 0)
        If String.IsNullOrWhiteSpace(s) Then Return False
        Dim parts = s.Split(","c)
        If parts.Length <> 3 Then Return False
        Dim x, y, z As Double
        Dim ci = Globalization.CultureInfo.InvariantCulture
        Dim st = Globalization.NumberStyles.Any
        If Not Double.TryParse(parts(0), st, ci, x) Then Return False
        If Not Double.TryParse(parts(1), st, ci, y) Then Return False
        If Not Double.TryParse(parts(2), st, ci, z) Then Return False
        result = (x, y, z)
        Return True
    End Function












    ' ═══════════════════════════════════════════════════════════════════════════
    ' HOT BUCKET AND BUMP-SORT SYSTEM
    ' Unified scoring across WCS and UCS triangles. Sets are re-ordered by score every frame;
    ' sets that blocked last frame ("hot") sort to the top, the rest to the bottom.
    ' Hot membership is tracked by generation marks (hotMark/hotGen).
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Triangle set IDs currently present; kept in sync with triangleGroups by the add/remove mutators.
    Private allSetIds As New ConcurrentDictionary(Of Integer, Byte)()

    '*Legacy hot-set store. No longer authoritative: hot tracking moved to hotMark/hotGen below.
    ' Now only cleared by BeginFrameScoring/EndOfFrameCleanup, which is a no-op (it stays empty).
    Private hotSetIds As New ConcurrentDictionary(Of Integer, Byte)()

    ' Long-lived score per setId (aggregated & decayed over time)
    Private triangleSetSortScores As New ConcurrentDictionary(Of Integer, Integer)()

    ' Alias to the live sortedSetIdsBuffer, set during frame prep. Valid only within the current
    ' frame (cleared and refilled next frame).
    Private pregeneratedSortedSetIds As List(Of Integer) = Nothing

    ' Per-frame decay controls
    Private SCORE_BUMP_ON_BLOCK As Integer = IniManager.GetSectionInt("Tuning", "ScoreBumpOnBlock", 8)      ' how much to add when a set blocks
    Private SCORE_DECAY_PER_FRAME As Integer = IniManager.GetSectionInt("Tuning", "ScoreDecayPerFrame", 1)  ' how much to subtract each frame

    ' Concurrent triangle stores; plugins mutate these on their own threads. Every add or remove must
    ' bump membershipVersion or the build's per-set caches go stale (see AddTriangleInternal / RemoveAllTrianglesInSet).
    Public triangleGroups As New ConcurrentDictionary(Of Integer, ConcurrentBag(Of Integer))()
    Public trianglesById As New ConcurrentDictionary(Of Integer, Triangle)()

    ' Track which setIds currently exist
    Public sortedSetIds As New ConcurrentDictionary(Of Integer, Byte)()

    ' Reusable buffers for per-frame sorting
    Private sortScoresBuffer As New Dictionary(Of Integer, Integer)()
    Private sortedSetIdsBuffer As New List(Of Integer)()






    ' Bumped only by the two membership mutators; gates the membership caches.
    Private membershipVersion As Long = 0
    Private lastBuiltMembershipVersion As Long = Long.MinValue

    ' Build-thread-owned membership snapshot (thread-safe by isolation). Rebuilt only on version change.
    Private cachedSetIds As Integer() = Array.Empty(Of Integer)()
    Private cachedSetCount As Integer = 0
    Private cachedSetMembers As New Dictionary(Of Integer, Integer())()

    ' Generation-marked hot set: a set is hot this frame iff its mark equals hotGen. Replaces clearing
    ' a ConcurrentDictionary every frame (that Clear allocates a fresh bucket table when non-empty).
    Private hotMark As New ConcurrentDictionary(Of Integer, Integer)()
    Private hotGen As Integer = 1

    ' Live triangle count in the reused frameTriangles buffer. Consumers iterate to this, not .Length.
    Private frameTriangleCount As Integer = 0










    ' ═══════════════════════════════════════════════════════════════════════════
    ' FRAME TRIANGLE BUFFER
    ' Reused, over-sized FrameTriangle array, refilled in score order each frame with fresh AABBs.
    ' Valid entries are [0, frameTriangleCount); the tail holds stale entries from earlier frames.
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Wrapper: Triangle + AABB computed from current vertex positions
    Private Structure FrameTriangle
        Public Tri As Triangle
        Public MinX, MinY, MinZ, MaxX, MaxY, MaxZ As Double

        ' AABB computed fresh each frame (triangles move)
        Public Sub New(t As Triangle)
            Tri = t
            MinX = Math.Min(t.A.Item1, Math.Min(t.B.Item1, t.C.Item1))
            MinY = Math.Min(t.A.Item2, Math.Min(t.B.Item2, t.C.Item2))
            MinZ = Math.Min(t.A.Item3, Math.Min(t.B.Item3, t.C.Item3))
            MaxX = Math.Max(t.A.Item1, Math.Max(t.B.Item1, t.C.Item1))
            MaxY = Math.Max(t.A.Item2, Math.Max(t.B.Item2, t.C.Item2))
            MaxZ = Math.Max(t.A.Item3, Math.Max(t.B.Item3, t.C.Item3))
        End Sub
    End Structure

    ' Reused buffer (grows, never shrinks). Read only up to frameTriangleCount; .Length is capacity,
    ' not the live count.
    Private frameTriangles As FrameTriangle() = Array.Empty(Of FrameTriangle)()

    ' Per-frame copy of a MyObject; plugins mutate the live one on their own threads. Keep it free of
    ' reference-type fields, or the GC must scan the buffers below. X/Y/Z may straddle one UpdateLocation.
    Private Structure FrameObject
        Public UniqIdentifier As Integer
        Public StructureId As Integer
        Public X, Y, Z As Long
        Public ColorOverride As ObjectColor?

        Public Sub New(o As MyObject)
            UniqIdentifier = o.UniqIdentifier
            StructureId = o.StructureId
            Dim loc = o.Location
            X = loc.X
            Y = loc.Y
            Z = loc.Z
            ColorOverride = o.ColorOverride
        End Sub
    End Structure

    ' Reused buffers (grow, never shrink). Read only up to the matching count; .Length is capacity.
    Private frameObjectsWCS As FrameObject() = Array.Empty(Of FrameObject)()
    Private frameObjectCountWCS As Integer = 0
    Private frameObjectsUCS As FrameObject() = Array.Empty(Of FrameObject)()
    Private frameObjectCountUCS As Integer = 0

    ' Calls neither Count nor IsEmpty: each can seize every bucket lock and stall plugin writers.
    ' Grows in the loop where the triangle fill drops overflow: enumeration runs in bucket order, so a
    ' drop could lose a long-standing object and blank its cell for a frame.
    Private Sub SnapshotObjects(source As ConcurrentDictionary(Of Integer, MyObject),
                                ByRef buffer As FrameObject(), ByRef count As Integer)
        Dim idx As Integer = 0
        For Each kvp In source
            If idx = buffer.Length Then ReDim Preserve buffer(Math.Max(64, buffer.Length * 2) - 1)
            buffer(idx) = New FrameObject(kvp.Value)
            idx += 1
        Next
        count = idx
    End Sub

























    ' ═══════════════════════════════════════════════════════════════════════════
    ' OBJECT REMOVAL
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Removes all WCS objects for a given structureId — unchanged
    Sub RemoveObjectsByStructureId(structureId As Integer)
        Dim objectIds As ImmutableList(Of Integer) = Nothing
        If structureObjectIDs.TryGetValue(structureId, objectIds) Then
            For Each objId In objectIds
                objectDictionary.TryRemove(objId, Nothing)
            Next
            structureObjectIDs.TryRemove(structureId, objectIds)
        End If
        structureDrawState.TryRemove(structureId, Nothing)
    End Sub

    ' Removes all UCS objects for a given structureId — NEW
    Sub RemoveObjectsByStructureId_UCS(structureId As Integer)
        Dim objectIds As ImmutableList(Of Integer) = Nothing
        If structureObjectIDs_UCS.TryGetValue(structureId, objectIds) Then
            For Each objId In objectIds
                objectDictionary_UCS.TryRemove(objId, Nothing)
            Next
            structureObjectIDs_UCS.TryRemove(structureId, objectIds)
        End If
        structureDrawState_UCS.TryRemove(structureId, Nothing)
    End Sub

    ' Removes objects AND their ids from structureObjectIDs.
    ' The zone teardown prunes only objectDictionary,
    ' so dead ids (would otherwise but for this) pile up in the structure list.
    Public Sub RemoveObjectIdsFromStructure(structureId As Integer, ids As List(Of Integer))
        If ids Is Nothing OrElse ids.Count = 0 Then Return
        Dim doomed As New HashSet(Of Integer)(ids)
        For Each id In doomed
            objectDictionary.TryRemove(id, Nothing)
        Next
        Dim updated As Boolean = False
        Do While Not updated
            Dim currentList As ImmutableList(Of Integer) = Nothing
            If Not structureObjectIDs.TryGetValue(structureId, currentList) Then Return
            Dim newList = currentList.RemoveAll(Function(k) doomed.Contains(k))
            updated = structureObjectIDs.TryUpdate(structureId, newList, currentList)
        Loop
    End Sub












    Sub PrintAllMargins(marginMgr As Margins.MarginManager)
        Dim marginIDs = marginMgr.GetAllMarginIDs()
        Console.WriteLine("Row Margins: " & String.Join(", ", marginIDs("row")))
        Console.WriteLine("Column Margins: " & String.Join(", ", marginIDs("column")))
    End Sub











    Public observerLocation As String = ""
    Public mccommand As String = "dummy data"
    Dim mccommandidemp As String = "clear"
    Dim rightclickcoord As String = ""
    Dim rightlickidemp As String = "clear"
    Dim leftclickcoord As String = ""
    Dim leftlickidemp As String = "clear"

    Private lastMccommandIdemp As String = ""
    Private lastRightclickIdemp As String = ""
    Private lastLeftclickIdemp As String = ""















    ' The specific set/margin IDs are local implementation details – not exposed.
    Public Sub CreateDefaultMarginSetsOnce()
        ' If either default set already exists, assume both exist and bail out.
        Dim existing = marginMgr.GetAllMarginSetNames()
        If existing IsNot Nothing AndAlso
       existing.Contains("DefaultTopSet") AndAlso
       existing.Contains("DefaultBottomSet") Then
            Exit Sub
        End If

        ' --- Top panel default margins at (0,0,0,0) ---
        marginMgr.CreateMargin("DefaultTop_TopRow", MarginType.RowMargin, PanelType.TopPanel, 0, Nothing, False)
        marginMgr.CreateMargin("DefaultTop_BottomRow", MarginType.RowMargin, PanelType.TopPanel, 0, Nothing, False)
        marginMgr.CreateMargin("DefaultTop_LeftColumn", MarginType.ColumnMargin, PanelType.TopPanel, Nothing, 0, False)
        marginMgr.CreateMargin("DefaultTop_RightColumn", MarginType.ColumnMargin, PanelType.TopPanel, Nothing, 0, False)

        marginMgr.CreateMarginSet(
        "DefaultTopSet",
        "DefaultTop_TopRow",
        "DefaultTop_BottomRow",
        "DefaultTop_LeftColumn",
        "DefaultTop_RightColumn"
    )

        ' --- Bottom panel default margins at (0,0,0,0) ---
        marginMgr.CreateMargin("DefaultBottom_TopRow", MarginType.RowMargin, PanelType.BottomPanel, 0, Nothing, False)
        marginMgr.CreateMargin("DefaultBottom_BottomRow", MarginType.RowMargin, PanelType.BottomPanel, 0, Nothing, False)
        marginMgr.CreateMargin("DefaultBottom_LeftColumn", MarginType.ColumnMargin, PanelType.BottomPanel, Nothing, 0, False)
        marginMgr.CreateMargin("DefaultBottom_RightColumn", MarginType.ColumnMargin, PanelType.BottomPanel, Nothing, 0, False)

        marginMgr.CreateMarginSet(
        "DefaultBottomSet",
        "DefaultBottom_TopRow",
        "DefaultBottom_BottomRow",
        "DefaultBottom_LeftColumn",
        "DefaultBottom_RightColumn"
    )
    End Sub














    Public thinnedDict As New ConcurrentDictionary(Of Integer, MyObject)



    ' Response handling for HTTP server
    ' IMPORTANT: Always use UTF8Encoding(False) with StreamWriter.
    ' Encoding.UTF8 causes StreamWriter to prepend a 3-byte UTF-8 BOM, breaking the client parser.
    ' Declaration order matters in a VB Module: Utf8NoBom and rawResponseStream MUST precede rawResponseWriter.
    Private ReadOnly Utf8NoBom As New UTF8Encoding(encoderShouldEmitUTF8Identifier:=False)
    Private ReadOnly rawResponseStream As New MemoryStream()
    Private ReadOnly rawResponseWriter As New StreamWriter(rawResponseStream, Utf8NoBom, 4096, leaveOpen:=True)
    Private ReadOnly packedResponseStream As New MemoryStream()
    Private ReadOnly CrLfChars As Char() = {ControlChars.Cr, ControlChars.Lf}
    Private responseReady As Boolean = False
    Private processingLock As New Object()



    Sub Main()

        AddHandler marginMgr.MarginChanged, AddressOf OnMarginChanged

        CreateDefaultMarginSetsOnce()


        'scattering()


        'CreateGridLinesGrid(-250, 70, -78, 90210, 10, 10, 2000, 1000)
        'Console.WriteLine("created grid lines")
        'Console.WriteLine(objectDictionary.Count)
        '      ThinEvenSpatiallyAdaptiveAuto(objectDictionary, thinnedDict, 50000, userCoordinates, 500, 10, 20)
        'Console.WriteLine("Thinned objectDictionary")
        'Console.WriteLine(objectDictionary.Count)


        Console.WriteLine("pre-plugin 3D objects loaded")
        ' Create API implementation (for plugins to use)
        'CommandConfig.InitializeCommands()
        Dim apiImpl As CurrentApiImpl = New CurrentApiImpl(marginMgr)
        Dim pluginManager As PluginManager = New PluginManager()
        pluginManager.LoadPlugins()





        'PruneDistantObjects()




        InitializeFrameCaches()

        InitializeSortedSetIds()

        SyncLock processingLock
            responseReady = False
        End SyncLock
        Task.Run(Sub() ProcessData())



        ' Start HTTP server on its own thread
        Dim httpThread As New Thread(Sub() RunHttpServer(apiImpl, pluginManager, marginMgr))
        httpThread.IsBackground = True ' Optional: make it a background thread
        httpThread.Start()

        ' The main thread is now free to do other things (e.g., console UI, periodic updates, plugin launching, etc.)
        ' Example: You could add a simple loop to keep Main alive, or process other commands:
        While True
            ' You could add a console menu, periodic logging, etc.
            Thread.Sleep(1000)
        End While
    End Sub





    ' Consecutive failed requests; logged as failedFrames is, for the same reason.
    Private failedRequests As Integer = 0

    ' Longest a request waits for the frame in progress: far past any sound frame. A longer one gets 429.
    Private Const FrameWaitMs As Integer = 1000

    ' A smaller reply goes unpacked: below this, gzip's own framing and header outweigh what it saves.
    Private Const GzipMinBytes As Integer = 150




    Sub RunHttpServer(apiImpl As CurrentApiImpl, pluginManager As PluginManager, marginMgr As Margins.MarginManager)
        Dim listener As New HttpListener()
        listener.Prefixes.Add("http://+:8080/")
        listener.Start()
        Console.WriteLine("Server started. Listening for requests...")

        While True
            Dim context As HttpListenerContext = listener.GetContext()
            Dim request As HttpListenerRequest = context.Request
            Dim response As HttpListenerResponse = context.Response

            ' An uncaught throw on this thread ends the whole process, so each request is caught here.
            ' GetContext stays outside: if the listener itself fails, nothing in this loop can mend it.
            Dim delivered As Boolean = False
            Try
                If request.HttpMethod = "POST" AndAlso request.Url.LocalPath = "/data" Then
                    Dim canRespondNow As Boolean

                    ' Hold the request until the frame in progress is done, instead of answering 429 at once.
                    ' The client keeps one request out at a time, so a frame slower than its 50 ms poll goes
                    ' out the moment it is ready, not at the next poll. Past FrameWaitMs: 429, as before.
                    SyncLock processingLock
                        If Not responseReady Then Monitor.Wait(processingLock, FrameWaitMs)
                        canRespondNow = responseReady
                    End SyncLock


                    If Not canRespondNow Then
                        response.StatusCode = 429 ' 429-Client is making requests too fast.
                        Dim errBytes = Encoding.UTF8.GetBytes("Server busy or not ready")
                        response.ContentLength64 = errBytes.Length
                        response.OutputStream.Write(errBytes, 0, errBytes.Length)
                        response.OutputStream.Close()
                        response.Close()
                        Continue While
                    End If



                    Using reader As New StreamReader(request.InputStream, Encoding.UTF8)
                        Dim jsonString As String = reader.ReadToEnd()
                        Dim jsonDocument As JsonDocument = JsonDocument.Parse(jsonString)
                        Dim rootElement As JsonElement = jsonDocument.RootElement

                        ' Short keys keep the request small. Each value is the client's own string, unrounded:
                        ' p observerLocation, c observedLocation, e gazeEye, d gazeDir, v gazeValid. The client's
                        ' "w" (its world) is not read, as gazeWorld never was.
                        observerLocation = JsonElementToString(rootElement.GetProperty("p"))
                        observedLocation = JsonElementToString(rootElement.GetProperty("c"))
                        gazeEyeStr = JsonElementToString(rootElement.GetProperty("e"))
                        gazeDirStr = JsonElementToString(rootElement.GetProperty("d"))
                        gazeValidStr = JsonElementToString(rootElement.GetProperty("v"))

                        ' An event comes as [value, idemp]. The client leaves a pair out only when both are exactly
                        ' its idle values, the same ones set here, so each field always holds what the client
                        ' holds, as when all six came every time. A coordinate set without its idemp still comes.

                        Dim ev As JsonElement
                        If rootElement.TryGetProperty("m", ev) Then
                            mccommand = JsonElementToString(ev(0))
                            mccommandidemp = JsonElementToString(ev(1))
                        Else
                            mccommand = "dummy data"
                            mccommandidemp = "clear"
                        End If
                        If rootElement.TryGetProperty("r", ev) Then
                            rightclickcoord = JsonElementToString(ev(0))
                            rightlickidemp = JsonElementToString(ev(1))
                        Else
                            rightclickcoord = "dummy data"
                            rightlickidemp = "clear"
                        End If
                        If rootElement.TryGetProperty("l", ev) Then
                            leftclickcoord = JsonElementToString(ev(0))
                            leftlickidemp = JsonElementToString(ev(1))
                        Else
                            leftclickcoord = "dummy data"
                            leftlickidemp = "clear"
                        End If

                        ' "s" comes only while the client asks for a resync: the cells it had drawn when it asked.
                        ' Not an array means a stray old-style flag; skipped, so it cannot fail every request.
                        Dim cellsEl As JsonElement
                        If rootElement.TryGetProperty("s", cellsEl) AndAlso cellsEl.ValueKind = JsonValueKind.Array Then
                            Dim cells As New List(Of (Double, Double, Double))()
                            For Each item In cellsEl.EnumerateArray()
                                Dim cell As (Double, Double, Double)
                                If TryParseTriple(JsonElementToString(item), cell) Then cells.Add(cell)
                            Next
                            resyncCells = cells
                            resyncRequested = True
                            Console.WriteLine($"[HTTP] Resync requested; the client reports {cells.Count} drawn cell(s).")
                        End If






                    End Using


                    'If Not mccommandidemp = "clear" AndAlso Not mccommandidemp = "dummy data" AndAlso Not mccommandidemp = lastMccommandIdemp Then
                    '    Console.WriteLine("command idemp")
                    '    Console.WriteLine(mccommandidemp)
                    '    lastMccommandIdemp = mccommandidemp
                    'End If








                    ' Right Click Idemp
                    If Not rightlickidemp = "clear" AndAlso Not rightlickidemp = "dummy data" AndAlso Not rightlickidemp = lastRightclickIdemp Then
                        Console.WriteLine("right click idemp")
                        Console.WriteLine(rightlickidemp)
                        lastRightclickIdemp = rightlickidemp

                        ' Parse observed location
                        Dim coords = observedLocation.Split(","c)
                        Dim x = CInt(coords(0))
                        Dim y = CInt(coords(1))
                        Dim z = CInt(coords(2))

                        ' Get cell info
                        Dim cellResult = GetCellFromWorld(panelData, x, y, z)

                        TryAcquireEventAggregator()
                        CallEventAggregator("NotifyMouseClickRight", cellResult.Panel, cellResult.Row, cellResult.Col, cellResult.Found)
                    End If

                    ' Left Click Idemp
                    If Not leftlickidemp = "clear" AndAlso Not leftlickidemp = "dummy data" AndAlso Not leftlickidemp = lastLeftclickIdemp Then
                        Console.WriteLine("left click idemp")
                        Console.WriteLine(leftlickidemp)
                        lastLeftclickIdemp = leftlickidemp

                        ' Parse observed location
                        Dim coords = observedLocation.Split(","c)
                        Dim x = CInt(coords(0))
                        Dim y = CInt(coords(1))
                        Dim z = CInt(coords(2))

                        ' Get cell info
                        Dim cellResult = GetCellFromWorld(panelData, x, y, z)

                        TryAcquireEventAggregator()
                        CallEventAggregator("NotifyMouseClickLeft", cellResult.Panel, cellResult.Row, cellResult.Col, cellResult.Found)
                    End If







                    ' Pre-compressed on the background ProcessData thread (TestBlocksPlusColors) when
                    ' payload >= GzipMinBytes. CommandHelper's http_request asks for gzip by default and
                    ' unpacks it in Java on its request thread; non-gzip clients or small replies fall
                    ' straight through to rawResponseStream.
                    Dim acceptEncoding = request.Headers("Accept-Encoding")
                    Dim outBuf As Byte()
                    Dim outLen As Integer
                    If packedResponseStream.Length > 0L AndAlso acceptEncoding IsNot Nothing AndAlso acceptEncoding.Contains("gzip", StringComparison.OrdinalIgnoreCase) Then
                        outBuf = packedResponseStream.GetBuffer()
                        outLen = CInt(packedResponseStream.Length)
                        response.AddHeader("Content-Encoding", "gzip")
                    Else
                        outBuf = rawResponseStream.GetBuffer()
                        outLen = CInt(rawResponseStream.Length)
                    End If
                    response.ContentLength64 = outLen

                    response.OutputStream.Write(outBuf, 0, outLen)
                    response.OutputStream.Close()
                    response.Close()
                    delivered = True



                    ' Ready: handle request 
                    'HandleMCCommand(zone, apiImpl, pluginManager, marginMgr)
                    'HandleMCCommand(apiImpl, pluginManager, marginMgr)


                    If Not String.IsNullOrEmpty(mccommandidemp) AndAlso mccommandidemp <> "clear" AndAlso mccommandidemp <> lastMccommandIdemp Then
                        'Console.WriteLine(mccommand)
                        ' Marked before running, as the clicks are: a command that throws is dropped, not
                        ' run again on each request until the client's ack lands.
                        lastMccommandIdemp = mccommandidemp
                        HandleMCCommand(apiImpl, pluginManager, marginMgr)
                        ' Optionally: clear mccommand value here if you want
                        mccommand = "dummy data"
                    End If




                    fillUserCoordinates(observerLocation)

                    'Console.WriteLine("[DEBUG] observerLocation: " & observerLocation)
                    'Console.WriteLine("[DEBUG] observedLocation: " & observedLocation)
                    'Console.WriteLine("[DEBUG] userCoordinates: " & userCoordinates.ToString())
                    ' |== Cursor ==|
                    ' Save and compute all info under the "last" key (or use session/user id if desired)
                    'UpdateObserverVectorData(userCoordinates, observedLocation)
                    'PrintObserverVectorData()
                    ' |============|

                Else
                    response.StatusCode = 404
                    response.Close()
                End If

                If failedRequests > 0 Then
                    Console.WriteLine($"[HTTP] Recovered after {failedRequests} failed request(s).")
                    failedRequests = 0
                End If
            Catch ex As Exception
                failedRequests += 1
                If failedRequests = 1 Then Console.WriteLine($"[HTTP] Request failed; later failures in this run are counted, not shown: {ex}")
                If Not delivered Then response.Abort()
            End Try

            ' Start the next frame only once this one reached the wire. Until then each request is sent the
            ' same frame again, which is harmless: every entry in a frame is an absolute block set.
            If Not delivered Then Continue While

            ' Trigger pre-processing of the next frame
            SyncLock processingLock
                responseReady = False
            End SyncLock
            Task.Run(Sub() ProcessData())

        End While
    End Sub

    Private Function JsonElementToString(element As JsonElement) As String
        Select Case element.ValueKind
            Case JsonValueKind.String
                Return element.GetString()
            Case JsonValueKind.Number
                Return element.GetRawText() ' ToString() on JsonElement returns the type name, use GetRawText() for the numeric value
            Case JsonValueKind.Null
                Return ""
            Case Else
                Return element.ToString()
        End Select
    End Function




















    Sub fillUserCoordinates(playerData As String)
        Dim s As String = New String(playerData)
        Dim haveFloat As String() = s.Split(New Char() {","c})
        lastRawInputCoordinates.Item1 = CInt(haveFloat(0))
        lastRawInputCoordinates.Item2 = CInt(haveFloat(1)) + 2 ' Adding 2 to Y for "player height"
        lastRawInputCoordinates.Item3 = CInt(haveFloat(2))
    End Sub









    ' ═══════════════════════════════════════════════════════════════════════════
    ' OBJECT DICTIONARIES — 
    ' ═══════════════════════════════════════════════════════════════════════════

    ' WCS objects (original)
    Public structureDrawState As New ConcurrentDictionary(Of Integer, Boolean)
    Public objectDictionary As New ConcurrentDictionary(Of Integer, MyObject)
    Public structureObjectIDs As New ConcurrentDictionary(Of Integer, ImmutableList(Of Integer))()

    ' UCS objects — 
    Public structureDrawState_UCS As New ConcurrentDictionary(Of Integer, Boolean)
    Public objectDictionary_UCS As New ConcurrentDictionary(Of Integer, MyObject)
    Public structureObjectIDs_UCS As New ConcurrentDictionary(Of Integer, ImmutableList(Of Integer))()

    Private objectsIntersectionDict As New ConcurrentDictionary(Of Integer, IntersectionHistory)

    ' Double-buffered frame dictionaries — swap instead of allocate+copy
    Private frameColorDictA As New Dictionary(Of (Double, Double, Double), ObjectColor)()
    Private frameColorDictB As New Dictionary(Of (Double, Double, Double), ObjectColor)()
    Private frameIsInteriorA As New Dictionary(Of (Double, Double, Double), Boolean)()
    Private frameIsInteriorB As New Dictionary(Of (Double, Double, Double), Boolean)()
    Private useBufferA As Boolean = True

    ' A client's resync request: set by the HTTP thread, consumed by the next frame to commit. No lock:
    ' the HTTP thread reads a request only while no frame is being built (responseReady is True).
    Private resyncRequested As Boolean = False
    Private resyncCells As List(Of (Double, Double, Double)) = Nothing


    ' Default scheme: all ranks 0 = every contest ties = legacy first-writer
    ' twinkle, byte-for-byte the behavior before this feature existed. Active
    ' until a plugin volunteers otherwise (contract C4 in Current.PluginApi).
    ' MUST be declared BEFORE _currentColorScheme - Module field initializers
    ' run in declaration order; reversed, the latter would be born Nothing.
    Public ReadOnly DefaultColorScheme As New ColorScheme("Default")

    Private _currentColorScheme As ColorScheme = DefaultColorScheme
    Public Property CurrentColorScheme As ColorScheme
        Get
            Return Volatile.Read(_currentColorScheme)
        End Get
        Set(value As ColorScheme)
            If value IsNot Nothing Then Volatile.Write(_currentColorScheme, value)
        End Set
    End Property

    ' Per-frame rank snapshot (contract C3), keyed (reference, Version) - the
    ' EnsureUcsCache pattern verbatim, seeded per R2 so the first frame builds.
    ' Initial table is all-neutral, so even an unrun snapshot is harmless.
    ' NOTE: VB sizes an array by its UPPER BOUND, so this is MaxObjectColor + 1
    ' slots, index 0 unused because ObjectColor begins at 1. Never write +1/-1.
    Private _frameRanks As Integer() = New Integer(MaxObjectColor) {}
    Private _frameSchemeRef As ColorScheme = Nothing
    Private _frameSchemeVersion As Long = Long.MinValue

    Private Sub EnsureFrameRanks()
        Dim cs = CurrentColorScheme          ' never Nothing: initializer + setter guard
        Dim v = cs.Version
        If cs Is _frameSchemeRef AndAlso v = _frameSchemeVersion Then Return
        _frameSchemeRef = cs
        _frameSchemeVersion = v
        _frameRanks = cs.SnapshotRanks()
    End Sub




    ' ═══════════════════════════════════════════════════════════════════════════
    ' PROCESS DATA — 
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Consecutive failed frames. The first of a run is logged in full and the rest only counted: a fault
    ' that repeats every frame would otherwise bury the console at the poll rate.
    Private failedFrames As Integer = 0

    Public Sub ProcessData()
        ' The Finally sets responseReady on every exit. Without it, one throw left the flag False for good:
        ' this Task faulted unseen and the HTTP thread answered 429 for ever.
        Try
            '-----------------------------------------------------------------------
            ' OBSERVER SETTLING — detect when player stops moving
            '-----------------------------------------------------------------------
            If lastRawInputCoordinates.Equals(lastInputCoordinates) Then
                stationaryFrameCount += 1
                If stationaryFrameCount >= requiredStationaryFrames Then
                    userCoordinates = lastRawInputCoordinates
                End If
            Else
                stationaryFrameCount = 1
            End If
            lastInputCoordinates = lastRawInputCoordinates

            UpdateObserverVectorData(userCoordinates, observedLocation)


            UpdateGazeRay()








            '-----------------------------------------------------------------------
            ' SNAPSHOTS — fast copies for parallel processing
            '-----------------------------------------------------------------------
            Dim structureDrawStateSnapshot = New Dictionary(Of Integer, Boolean)(structureDrawState)
            Dim structureDrawStateSnapshot_UCS = New Dictionary(Of Integer, Boolean)(structureDrawState_UCS)

            GenerateResponseString(
                structureDrawStateSnapshot,
                structureDrawStateSnapshot_UCS
            )

            If failedFrames > 0 Then
                Console.WriteLine($"[ProcessData] Recovered after {failedFrames} failed frame(s).")
                failedFrames = 0
            End If

            ' Render debug info about triangle sorting to console (HUD)
            ' ########################################################################## RenderTriangleSortDebugOverlay()
            'RenderTriangleSortDebugOverlay()

            ' Show the response payload as it is in its deployed form (must stay before Finally/responseReady = True)
            'Console.WriteLine(Utf8NoBom.GetString(rawResponseStream.GetBuffer(), 0, CInt(rawResponseStream.Length)))

        Catch ex As Exception
            ' Empty delta: the client holds its picture and the idemp echo stays current. Sound only because
            ' GenerateResponseString swaps its buffers last, so a failed frame committed nothing. Clear the
            ' builders first: a fault before GenerateResponseString leaves last frame's text in them.
            failedFrames += 1
            If failedFrames = 1 Then Console.WriteLine($"[ProcessData] Frame failed; empty deltas until one succeeds: {ex}")
            For Each sb In CachedColorBuilders.Values
                sb.Clear()
            Next
            TestBlocksPlusColors(CachedColorBuilders)


        Finally
            SyncLock processingLock
                responseReady = True
                ' Wakes the HTTP thread if a request waits for this frame.
                Monitor.Pulse(processingLock)
            End SyncLock
        End Try


    End Sub









    ' ═══════════════════════════════════════════════════════════════════════════
    ' CACHED HOLLOW BOUNDS — set once in InitializeFrameCaches
    ' ═══════════════════════════════════════════════════════════════════════════

    Private HollowMinX, HollowMaxX As Integer
    Private HollowMinY, HollowMaxY As Integer
    Private HollowMinZ, HollowMaxZ As Integer

    ' Cached static PanelBounds
    Private CachedPanelBounds As PanelBounds = Nothing


    ' Cached StringBuilder dictionary for each ObjectColor, and for the two keys below
    Private CachedColorBuilders As Dictionary(Of ObjectColor, StringBuilder) = Nothing

    ' Builder keys past the last real color, for glowstone inside the hollow and air on a panel. There each
    ' differs from the background, so it gets a segment of its own that the client tracks as drawn. Keys
    ' only: RecordResult lets no out-of-range color into a frame. They live in the dictionary so that every
    ' clear of the builders clears them too.
    Private Const GlowInHollow As ObjectColor = CType(MaxObjectColor + 1, ObjectColor)
    Private Const AirOnPanel As ObjectColor = CType(MaxObjectColor + 2, ObjectColor)











    ' ═══════════════════════════════════════════════════════════════════════════
    ' INITIALIZE FRAME CACHES — 
    ' ═══════════════════════════════════════════════════════════════════════════

    Public Sub InitializeFrameCaches()
        ' Cache PanelBounds (after panelData is ready)
        CachedPanelBounds = New PanelBounds()

        ' Cache hollow bounds for interior checks
        HollowMinX = Math.Min(panelData.West_a.Item1, panelData.East_a.Item1)
        HollowMaxX = Math.Max(panelData.West_a.Item1, panelData.East_a.Item1)
        HollowMinY = Math.Min(panelData.Bottom_a.Item2, panelData.Top_a.Item2)
        HollowMaxY = Math.Max(panelData.Bottom_a.Item2, panelData.Top_a.Item2)
        HollowMinZ = Math.Min(panelData.North_a.Item3, panelData.South_a.Item3)
        HollowMaxZ = Math.Max(panelData.North_a.Item3, panelData.South_a.Item3)

        ' Get all enum values as an array
        Dim colors As ObjectColor() = DirectCast([Enum].GetValues(GetType(ObjectColor)), ObjectColor())

        ' Create the dictionary with known capacity
        Dim dict As New Dictionary(Of ObjectColor, StringBuilder)(colors.Length)

        ' Populate the dictionary
        For Each color As ObjectColor In colors
            dict(color) = New StringBuilder()
        Next
        dict(GlowInHollow) = New StringBuilder()
        dict(AirOnPanel) = New StringBuilder

        ' Assign to the cache
        CachedColorBuilders = dict

        ' Auto-align UCS to holodeck center — 
        InitializeDefaultUCS()
    End Sub








    ' ═══════════════════════════════════════════════════════════════════════════
    ' GENERATE RESPONSE STRING — 
    ' ═══════════════════════════════════════════════════════════════════════════

    Public Sub GenerateResponseString(
        structureDrawState As Dictionary(Of Integer, Boolean),
        structureDrawState_UCS As Dictionary(Of Integer, Boolean)
    )

        '-----------------------------------------------------------------------
        ' INITIALIZATION — cache pulls and per-call containers
        '-----------------------------------------------------------------------
        Dim bounds As PanelBounds = CachedPanelBounds


        EnsureFrameRanks()
        Dim frameRanks As Integer() = _frameRanks

        ' Clear and reuse cached colorBuilders
        For Each sb In CachedColorBuilders.Values
            sb.Clear()
        Next
        Dim colorBuilders = CachedColorBuilders

        Dim tempObjectsIntersectionDict As New ConcurrentDictionary(Of Integer, IntersectionHistory)()

        ' Separate results for WCS and UCS — 
        Dim wcsResults As New ConcurrentDictionary(Of (Double, Double, Double), ObjectColor)()
        Dim ucsResults As New ConcurrentDictionary(Of (Double, Double, Double), ObjectColor)()














        '-----------------------------------------------------------------------
        ' FRAME PREPARATION — refill the reused triangle buffer in score order with fresh AABBs;
        ' rebuilds per-set membership caches only when membershipVersion changed.
        '-----------------------------------------------------------------------
        PrepareFrameTrianglesAndScoring()
        ' Objects are copied just after triangles, so occlusion tests near-simultaneous data. The draw-state
        ' copies in ProcessData are older: a visibility change made between the two shows one frame late.

        SnapshotObjects(objectDictionary, frameObjectsWCS, frameObjectCountWCS)
        SnapshotObjects(objectDictionary_UCS, frameObjectsUCS, frameObjectCountUCS)

        '-----------------------------------------------------------------------
        ' OBSERVER POSITIONS — precompute in both CS — 
        '-----------------------------------------------------------------------
        Dim obsWCS = (CDbl(userCoordinates.Item1), CDbl(userCoordinates.Item2), CDbl(userCoordinates.Item3))
        Dim obsUCS = CurrentUCS.ToUCS(obsWCS)

        '-----------------------------------------------------------------------
        ' VIRTUAL HOLODECK BOUNDS — transform to UCS for interior checks — 
        '-----------------------------------------------------------------------
        Dim ucsMin = CurrentUCS.ToUCS((CDbl(HollowMinX), CDbl(HollowMinY), CDbl(HollowMinZ)))
        Dim ucsMax = CurrentUCS.ToUCS((CDbl(HollowMaxX), CDbl(HollowMaxY), CDbl(HollowMaxZ)))
        Dim uMinX = Math.Min(ucsMin.Item1, ucsMax.Item1)
        Dim uMaxX = Math.Max(ucsMin.Item1, ucsMax.Item1)
        Dim uMinY = Math.Min(ucsMin.Item2, ucsMax.Item2)
        Dim uMaxY = Math.Max(ucsMin.Item2, ucsMax.Item2)
        Dim uMinZ = Math.Min(ucsMin.Item3, ucsMax.Item3)
        Dim uMaxZ = Math.Max(ucsMin.Item3, ucsMax.Item3)



















        frameBlockCounts.Clear()

        '-----------------------------------------------------------------------
        ' WCS OBJECT PROCESSING — uses frozen FrameObject coordinates against frozen frameTriangles
        '-----------------------------------------------------------------------
        Dim wcsObjects = frameObjectsWCS
        Dim wcsCount = frameObjectCountWCS
        Parallel.For(Of Dictionary(Of Integer, Integer))(
            0,
            wcsCount,
            Function() New Dictionary(Of Integer, Integer)(),
            Function(i As Integer, loopState As ParallelLoopState, localCounts As Dictionary(Of Integer, Integer)) As Dictionary(Of Integer, Integer)
                Dim obj = wcsObjects(i)

                ' Structure visibility check. No entry means shown: TryGetValue writes False on a
                ' miss, so the old "= True" never held and such objects were hidden.
                Dim structureOnNow As Boolean
                If structureDrawState.TryGetValue(obj.StructureId, structureOnNow) AndAlso Not structureOnNow Then Return localCounts

                Dim objWCS = (CDbl(obj.X), CDbl(obj.Y), CDbl(obj.Z))

                ' Ray obstruction check — MODIFIED: cross-system aware
                If IsRayBlocked(obsWCS, objWCS, obsUCS, localCounts) Then Return localCounts

                ' Interior check and panel intersection
                Dim coord = ComputeFinalCoord(objWCS, obsWCS, bounds)
                If coord.Item1 = Integer.MinValue Then Return localCounts

                ' Record intersection
                RecordResult(obj, coord, tempObjectsIntersectionDict, wcsResults, frameRanks)
                Return localCounts
            End Function,
            AddressOf MergeLocalBlockCounts)

        '-----------------------------------------------------------------------
        ' UCS OBJECT PROCESSING — uses frozen FrameObject coordinates against frozen frameTriangles
        ' Objects stored in UCS space, transformed to WCS for panel intersection
        '-----------------------------------------------------------------------
        Dim ucsObjects = frameObjectsUCS
        Dim ucsCount = frameObjectCountUCS
        Parallel.For(Of Dictionary(Of Integer, Integer))(
            0,
            ucsCount,
            Function() New Dictionary(Of Integer, Integer)(),
            Function(i As Integer, loopState As ParallelLoopState, localCounts As Dictionary(Of Integer, Integer)) As Dictionary(Of Integer, Integer)
                Dim obj = ucsObjects(i)

                ' Structure visibility check. No entry means shown: TryGetValue writes False on a
                ' miss, so the old "= True" never held and such objects were hidden.
                Dim structureOnNow As Boolean
                If structureDrawState_UCS.TryGetValue(obj.StructureId, structureOnNow) AndAlso Not structureOnNow Then Return localCounts

                ' Object coordinates in UCS space
                Dim objUCS = (CDbl(obj.X), CDbl(obj.Y), CDbl(obj.Z))
                ' Transform to WCS for panel intersection
                Dim objWCS = CurrentUCS.ToWCS(objUCS)

                ' Ray obstruction check — cross-system
                If IsRayBlocked(obsWCS, objWCS, obsUCS, localCounts) Then Return localCounts

                ' Interior check in UCS space (virtual holodeck)
                Dim isInteriorUCS = objUCS.Item1 > uMinX AndAlso objUCS.Item1 < uMaxX AndAlso
                                    objUCS.Item2 > uMinY AndAlso objUCS.Item2 < uMaxY AndAlso
                                    objUCS.Item3 > uMinZ AndAlso objUCS.Item3 < uMaxZ

                Dim coord As (Integer, Integer, Integer)
                If isInteriorUCS Then
                    ' Interior: use transformed WCS position directly
                    coord = (CInt(Math.Round(objWCS.Item1)), CInt(Math.Round(objWCS.Item2)), CInt(Math.Round(objWCS.Item3)))
                Else
                    ' Exterior: compute panel intersection in WCS
                    coord = ComputeFinalCoord(objWCS, obsWCS, bounds)
                    If coord.Item1 = Integer.MinValue Then Return localCounts
                End If

                ' Record intersection
                RecordResult(obj, coord, tempObjectsIntersectionDict, ucsResults, frameRanks)
                Return localCounts
            End Function,
            AddressOf MergeLocalBlockCounts)

        ' Apply clamped per-set block scores and hot marks once on the single frame thread
        ApplyFrameTriangleBlockScores()




















        '-----------------------------------------------------------------------
        ' POST-PROCESSING — merge thread-local intersections
        '-----------------------------------------------------------------------
        For Each tempIntersectionEntry In tempObjectsIntersectionDict
            objectsIntersectionDict(tempIntersectionEntry.Key) = tempIntersectionEntry.Value
        Next

        '-----------------------------------------------------------------------
        ' COLOR DIFFERENCE ENGINE — WCS priority over UCS
        ' System precedence, NOT color precedence: WCS always beats UCS at a
        ' shared cell regardless of scheme. The scheme governed the contest
        ' WITHIN each system, upstream in RecordResult. Untouched by design.
        '-----------------------------------------------------------------------
        Dim currentFrameColorDict As Dictionary(Of (Double, Double, Double), ObjectColor)
        Dim previousFrameColorDict As Dictionary(Of (Double, Double, Double), ObjectColor)
        Dim currentFrameIsInterior As Dictionary(Of (Double, Double, Double), Boolean)
        Dim previousFrameIsInterior As Dictionary(Of (Double, Double, Double), Boolean)

        If useBufferA Then
            currentFrameColorDict = frameColorDictA
            previousFrameColorDict = frameColorDictB
            currentFrameIsInterior = frameIsInteriorA
            previousFrameIsInterior = frameIsInteriorB
        Else
            currentFrameColorDict = frameColorDictB
            previousFrameColorDict = frameColorDictA
            currentFrameIsInterior = frameIsInteriorB
            previousFrameIsInterior = frameIsInteriorA
        End If

        currentFrameColorDict.Clear()
        currentFrameIsInterior.Clear()

        ' WCS results first (priority) — 
        For Each kvp In wcsResults
            currentFrameColorDict(kvp.Key) = kvp.Value
            Dim cx = CInt(kvp.Key.Item1), cy = CInt(kvp.Key.Item2), cz = CInt(kvp.Key.Item3)
            currentFrameIsInterior(kvp.Key) = cx > HollowMinX AndAlso cx < HollowMaxX AndAlso
                                              cy > HollowMinY AndAlso cy < HollowMaxY AndAlso
                                              cz > HollowMinZ AndAlso cz < HollowMaxZ
        Next

        ' UCS results only where not claimed by WCS — 
        For Each kvp In ucsResults
            If Not currentFrameColorDict.ContainsKey(kvp.Key) Then
                currentFrameColorDict(kvp.Key) = kvp.Value
                Dim cx = CInt(kvp.Key.Item1), cy = CInt(kvp.Key.Item2), cz = CInt(kvp.Key.Item3)
                currentFrameIsInterior(kvp.Key) = cx > HollowMinX AndAlso cx < HollowMaxX AndAlso
                                                  cy > HollowMinY AndAlso cy < HollowMaxY AndAlso
                                                  cz > HollowMinZ AndAlso cz < HollowMaxZ
            End If
        Next

        ' RESYNC — the client reported every cell it shows. Cells this host does not hold join the previous
        ' picture (color 0 matches no real color), so the clear pass below removes them, and every current
        ' cell is sent again. The request is reset only after the swap, so a failed frame keeps it.
        Dim keyframe = resyncRequested
        If keyframe Then
            For Each cell In resyncCells
                If Not previousFrameColorDict.ContainsKey(cell) Then
                    previousFrameColorDict(cell) = CType(0, ObjectColor)
                    Dim cx = CInt(cell.Item1), cy = CInt(cell.Item2), cz = CInt(cell.Item3)
                    previousFrameIsInterior(cell) = cx > HollowMinX AndAlso cx < HollowMaxX AndAlso
                                                    cy > HollowMinY AndAlso cy < HollowMaxY AndAlso
                                                    cz > HollowMinZ AndAlso cz < HollowMaxZ
                End If
            Next
        End If

        ' Output new, erased, or color-changed blocks; on a resync, every block
        For Each currFrameEntry In currentFrameColorDict
            Dim coord = currFrameEntry.Key
            Dim colorNow = currFrameEntry.Value
            Dim colorPrev As ObjectColor = ObjectColor.Black
            Dim hadPrev = previousFrameColorDict.TryGetValue(coord, colorPrev)
            If keyframe OrElse (Not hadPrev) OrElse (colorPrev <> colorNow) Then
                ' Glowstone in the hollow and air on a panel are not background there. Their own segments let
                ' the client track them; the Black and WhiteDim segments then hold background only, save
                ' their test blocks.

                Dim segment = colorNow
                If colorNow = ObjectColor.Black AndAlso currentFrameIsInterior(coord) Then segment = GlowInHollow
                If colorNow = ObjectColor.WhiteDim AndAlso Not currentFrameIsInterior(coord) Then segment = AirOnPanel
                colorBuilders(segment).Append(coord.Item1).Append(","c).Append(coord.Item2).Append(","c).Append(coord.Item3).Append(";"c)
            End If

        Next

        ' Clear disappeared blocks: WhiteDim for interior, Black for panel
        For Each coord In previousFrameColorDict.Keys
            If Not currentFrameColorDict.ContainsKey(coord) Then
                Dim wasInterior As Boolean = False
                previousFrameIsInterior.TryGetValue(coord, wasInterior)
                If wasInterior Then
                    colorBuilders(ObjectColor.WhiteDim).Append(coord.Item1).Append(","c).Append(coord.Item2).Append(","c).Append(coord.Item3).Append(";"c)
                Else
                    colorBuilders(ObjectColor.Black).Append(coord.Item1).Append(","c).Append(coord.Item2).Append(","c).Append(coord.Item3).Append(";"c)
                End If
            End If
        Next

        ' Swap last: the swap commits this frame as the client's picture. Writing the response buffer first means a
        ' throw leaves nothing committed, which ProcessData's empty-delta fallback relies upon.
        TestBlocksPlusColors(colorBuilders)

        useBufferA = Not useBufferA
        If keyframe Then
            resyncRequested = False
            resyncCells = Nothing
        End If

    End Sub














    ' ═══════════════════════════════════════════════════════════════════════════
    ' COMPUTE FINAL COORD — 
    ' ═══════════════════════════════════════════════════════════════════════════





    'Private Function ComputeFinalCoord(objPos As (Double, Double, Double), obsWCS As (Double, Double, Double),
    '                                   bounds As PanelBounds, panelTypes As PanelType(), panelCount As Integer) As (Integer, Integer, Integer)
    '    If Not (Math.Abs(objPos.Item1) <= MaxPlottable AndAlso Math.Abs(objPos.Item2) <= MaxPlottable AndAlso
    '            Math.Abs(objPos.Item3) <= MaxPlottable) Then Return (Integer.MinValue, 0, 0)
    '    Dim ix = CInt(objPos.Item1), iy = CInt(objPos.Item2), iz = CInt(objPos.Item3)


    ' Past this an object lies on no panel and in no hollow (the Minecraft world ends at ±30,000,000),
    ' and the Long distance sums below overflow near 1.75e9 and fail the whole frame. NaN fails too.
    Private Const MaxPlottable As Double = 1000000000.0

    Private Function ComputeFinalCoord(objPos As (Double, Double, Double), obsWCS As (Double, Double, Double),
                                       bounds As PanelBounds) As (Integer, Integer, Integer)
        ' Not(<=) rather than >, so NaN is rejected too.
        If Not (Math.Abs(objPos.Item1) <= MaxPlottable AndAlso Math.Abs(objPos.Item2) <= MaxPlottable AndAlso
                Math.Abs(objPos.Item3) <= MaxPlottable) Then Return (Integer.MinValue, 0, 0)

        ' Long: the differences and squares below can overflow Integer.
        Dim x = CLng(objPos.Item1), y = CLng(objPos.Item2), z = CLng(objPos.Item3)

        If x > HollowMinX AndAlso x < HollowMaxX AndAlso
           y > HollowMinY AndAlso y < HollowMaxY AndAlso
           z > HollowMinZ AndAlso z < HollowMaxZ Then
            Return (CInt(x), CInt(y), CInt(z))
        End If

        Dim ux = CLng(obsWCS.Item1), uy = CLng(obsWCS.Item2), uz = CLng(obsWCS.Item3)
        Dim dx = x - ux, dy = y - uy, dz = z - uz
        Dim minDistSq As Long = Long.MaxValue
        Dim best As (Integer, Integer, Integer) = (Integer.MinValue, 0, 0)

        ' On a tie the earlier panel wins; do not reorder.
        For i = 0 To 5
            Dim panel As PanelType
            Dim t As Double   ' 0 = observer, 1 = object
            Select Case i
                Case 0 : panel = PanelType.BottomPanel : t = (panelData.Bottom_a.Item2 - uy) / dy
                Case 1 : panel = PanelType.NorthPanel : t = (panelData.North_a.Item3 - uz) / dz
                Case 2 : panel = PanelType.EastPanel : t = (panelData.East_a.Item1 - ux) / dx
                Case 3 : panel = PanelType.SouthPanel : t = (panelData.South_a.Item3 - uz) / dz
                Case 4 : panel = PanelType.WestPanel : t = (panelData.West_a.Item1 - ux) / dx
                Case 5 : panel = PanelType.TopPanel : t = (panelData.Top_a.Item2 - uy) / dy
                Case Else : Continue For
            End Select

            ' Ray parallel to panel: "/" yields Infinity or NaN, and both are skipped here.
            If Not (t >= 0.0 AndAlso t <= 1.0) Then Continue For

            Dim snap = (CInt(ux + t * dx), CInt(uy + t * dy), CInt(uz + t * dz))
            If Not bounds.IsPointWithinPanel(panel, snap) Then Continue For

            ' Nearest to the object, not to the observer.
            Dim sx = snap.Item1 - x, sy = snap.Item2 - y, sz = snap.Item3 - z
            Dim dSq = sx * sx + sy * sy + sz * sz
            If dSq < minDistSq Then
                minDistSq = dSq
                best = snap
            End If
        Next

        Return best
    End Function


    ' Record intersection and color. RANKED CONTEST: when a cell is claimed
    ' twice within one system's parallel pass, the higher-ranked color wins;
    ' equal ranks keep first-writer arrival order - the deliberate twinkle.
    ' WCS-over-UCS priority is untouched: it lives downstream in the merge.
    ' obj must stay a FrameObject copy: ColorOverride is read three times below. On a live MyObject a
    ' plugin clearing it between reads throws, faults ProcessData, and the server answers 429 for ever.
    Private Sub RecordResult(obj As FrameObject, coord As (Integer, Integer, Integer),
                            intersections As ConcurrentDictionary(Of Integer, IntersectionHistory),
                            results As ConcurrentDictionary(Of (Double, Double, Double), ObjectColor),
                            ranks As Integer())
        Dim c = (CDbl(coord.Item1), CDbl(coord.Item2), CDbl(coord.Item3))

        ' History tracking
        Dim oldRec As IntersectionHistory
        If Not objectsIntersectionDict.TryGetValue(obj.UniqIdentifier, oldRec) Then
            oldRec = New IntersectionHistory(c, c)
        End If
        intersections(obj.UniqIdentifier) = New IntersectionHistory(c, oldRec.Current)

        ' Determine this object's true color claim. Out-of-range casts (the
        ' CType(colorIndex, ObjectColor) seams permit them) fall back to White
        ' HERE, so only valid colors ever enter results - which makes every
        ' downstream lookup, ranks and colorBuilders alike, safe by construction.
        ' Each object carries its OWN color into the contest; the old shared
        ' override table let a racing writer recolor another's cell, which
        ' would have the ranks judging a contestant that was never present.
        Dim color = ObjectColor.White
        If obj.ColorOverride IsNot Nothing Then
            Dim oc = CInt(obj.ColorOverride.Value)
            If oc >= 1 AndAlso oc <= MaxObjectColor Then color = obj.ColorOverride.Value
        End If

        ' Lock-free ranked upsert: standard CAS loop over the concurrent map.
        ' TryAdd wins empty cells (rank never consulted - nothing to beat);
        ' TryUpdate replaces only while the incumbent is what we compared.
        Do
            Dim existing As ObjectColor
            If Not results.TryGetValue(c, existing) Then
                If results.TryAdd(c, color) Then Return
                Continue Do   ' lost the empty-cell race; re-read incumbent
            End If

            ' Bounds-checked rank compare: belt and braces. Because 'color' is
            ' sanitized above and this method is the sole writer to 'results',
            ' 'existing' is also valid. The If OPERATOR short-circuits, so
            ' ranks(ci) is never evaluated when out of range - never rewrite
            ' these as IIf, which evaluates every argument and would throw.
            Dim ci = CInt(color)
            Dim myRank = If(ci >= 1 AndAlso ci <= MaxObjectColor, ranks(ci), 0)
            Dim ei = CInt(existing)
            Dim exRank = If(ei >= 1 AndAlso ei <= MaxObjectColor, ranks(ei), 0)

            If myRank <= exRank Then Return   ' <= : ties keep incumbent = twinkle

            If results.TryUpdate(c, color, existing) Then Return
        Loop   ' incumbent moved under us; contest again
    End Sub

    Public allFrameTuples As New List(Of Tuple(Of StringBuilder, StringBuilder))















    ' ═══════════════════════════════════════════════════════════════════════════
    ' OUTPUT STRING — 
    ' ═══════════════════════════════════════════════════════════════════════════
    ' New on every start of the host and sent in every reply, so a client can tell the host restarted and
    ' has forgotten what it drew. Hex only, so it can never contain one of the reply's separators.
    Private ReadOnly hostSession As String = Guid.NewGuid().ToString("N").Substring(0, 8)


    ' The reply's segments in order, each color with the test blocks the original table gave it. The
    ' client's block table follows this order by position, so the two change together. Yellow sits
    ' third, out of enum order, as it always has. Segments 17 and 18 have no test blocks.
    Private ReadOnly ReplySegments As (Color As ObjectColor, TestBlocks As String)() = {
        (ObjectColor.Black, "-370,73,-200;-370,72,-200"),
        (ObjectColor.White, "-370,75,-200;-370,74,-200"),
        (ObjectColor.Yellow, "-370,71,-200;-370,70,-200"),
        (ObjectColor.WhiteDim, "-370,75,-200;-370,74,-200"),
        (ObjectColor.GreyLight, "-370,71,-200;-370,70,-200"),
        (ObjectColor.Grey, "-370,73,-200;-370,72,-200"),
        (ObjectColor.Brown, "-370,75,-200;-370,74,-200"),
        (ObjectColor.Red, "-370,71,-200;-370,70,-200"),
        (ObjectColor.Orange, "-370,73,-200;-370,72,-200"),
        (ObjectColor.Lime, "-370,75,-200;-370,74,-200"),
        (ObjectColor.Green, "-370,71,-200;-370,70,-200"),
        (ObjectColor.Cyan, "-370,73,-200;-370,72,-200"),
        (ObjectColor.BlueLight, "-370,75,-200;-370,74,-200"),
        (ObjectColor.Blue, "-370,71,-200;-370,70,-200"),
        (ObjectColor.Purple, "-370,73,-200;-370,72,-200"),
        (ObjectColor.Magenta, "-370,75,-200;-370,74,-200"),
        (ObjectColor.Pink, "-370,71,-200;-370,70,-200"),
        (GlowInHollow, Nothing),
        (AirOnPanel, Nothing)}

    ' Heartbeat: one reply in HeartbeatEvery carries one color's test blocks, the colors taken in turn, so
    ' one pair of the six test blocks changes color about once a second at 20 frames a second, and the
    ' other replies carry none. Every reply counts, a failed frame's empty delta too, as before.
    Private Const HeartbeatEvery As Integer = 20
    Private heartbeatTick As Integer = 0


    Private Sub WriteSanitized(writer As StreamWriter, value As String)
        If String.IsNullOrEmpty(value) Then Return
        If value.IndexOfAny(CrLfChars) < 0 Then
            writer.Write(value)
            Return
        End If
        For Each ch In value
            If ch <> ControlChars.Cr AndAlso ch <> ControlChars.Lf Then
                writer.Write(ch)
            End If
        Next
    End Sub

    Private Sub TestBlocksPlusColors(colorBuilders As Dictionary(Of ObjectColor, StringBuilder))
        ' Reset first so Flush() drains any stale writer chars at offset 0 of already-allocated memory
        ' (cannot re-throw OOM on an oversized stream), then clear again to discard those drained bytes.
        rawResponseStream.SetLength(0)
        rawResponseWriter.Flush()
        rawResponseStream.SetLength(0)

        ' we put our idemp flags here (sanitized against CR/LF without allocating on clean strings)
        WriteSanitized(rawResponseWriter, mccommandidemp)
        rawResponseWriter.Write("!"c)
        WriteSanitized(rawResponseWriter, rightlickidemp)
        rawResponseWriter.Write("!"c)
        WriteSanitized(rawResponseWriter, leftlickidemp)
        ' Fourth field: the host session, so the client can tell the host restarted.
        rawResponseWriter.Write("!"c)
        rawResponseWriter.Write(hostSession)

        rawResponseWriter.Write("BEGIN%")

        ' The segment that carries this reply's test blocks, or -1. The first MaxObjectColor segments are
        ' the colors that have them. The count wraps after one round of them, so it can never overflow.
        Dim beat = If(heartbeatTick Mod HeartbeatEvery = 0, heartbeatTick \ HeartbeatEvery, -1)
        heartbeatTick = (heartbeatTick + 1) Mod (HeartbeatEvery * MaxObjectColor)

        For i = 0 To ReplySegments.Length - 1
            If i > 0 Then rawResponseWriter.Write("#"c)
            Dim segment = colorBuilders(ReplySegments(i).Color)
            If i = beat Then
                ' The test blocks follow the cells and absorb the last cell's ";".
                ' StreamWriter.Write(StringBuilder) walks StringBuilder.GetChunks() with zero string allocation.
                If segment.Length > 0 Then rawResponseWriter.Write(segment)
                rawResponseWriter.Write(ReplySegments(i).TestBlocks)
            ElseIf segment.Length > 0 Then
                ' With no test blocks to absorb it, drop the trailing ";" in O(1) before writing.
                ' Safe because CachedColorBuilders are cleared on the next frame (and on error fallback).
                segment.Length -= 1
                rawResponseWriter.Write(segment)
            End If
        Next

        rawResponseWriter.Write("END")
        rawResponseWriter.Flush()

        ' Pre-compress on the background ProcessData thread while responseReady is False, so RunHttpServer
        ' only selects and writes the ready buffer. Always reset packedResponseStream first so a small
        ' frame (or Catch empty delta) never leaves a previous frame's gzip bytes behind.
        ' Optimal over Fastest: about a seventh smaller, for about 0.1 ms more on a usual frame.
        packedResponseStream.SetLength(0)
        Dim rawLen As Integer = CInt(rawResponseStream.Length)
        If rawLen >= GzipMinBytes Then
            Using gz As New GZipStream(packedResponseStream, CompressionLevel.Optimal, leaveOpen:=True)
                gz.Write(rawResponseStream.GetBuffer(), 0, rawLen)
            End Using
        End If
    End Sub










    ' ═══════════════════════════════════════════════════════════════════════════
    ' OBJECT FACTORY — 
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Add WCS object — 
    Public Function AddMyObjectToFactory(x As Integer, y As Integer, z As Integer, structureId As Integer) As Integer
        Dim key As Integer = GetNextUniqId()
        Dim location As New Coordinates3D(x, y, z)
        Dim obj As New MyObject(location, key, structureId)
        objectDictionary.TryAdd(key, obj)
        structureDrawState.TryAdd(structureId, True)
        Dim updated As Boolean = False
        Do While Not updated
            Dim currentList As ImmutableList(Of Integer) = Nothing
            If structureObjectIDs.TryGetValue(structureId, currentList) Then
                Dim newList As ImmutableList(Of Integer) = currentList.Add(key)
                updated = structureObjectIDs.TryUpdate(structureId, newList, currentList)
            Else
                Dim newList As ImmutableList(Of Integer) = ImmutableList.Create(key)
                updated = structureObjectIDs.TryAdd(structureId, newList)
            End If
        Loop
        Return key
    End Function

    ' Add UCS object — NEW
    Public Function AddMyObjectToFactory_UCS(x As Integer, y As Integer, z As Integer, structureId As Integer) As Integer
        Dim key As Integer = GetNextUniqId()
        Dim location As New Coordinates3D(x, y, z)
        Dim obj As New MyObject(location, key, structureId)
        objectDictionary_UCS.TryAdd(key, obj)
        structureDrawState_UCS.TryAdd(structureId, True)
        Dim updated As Boolean = False
        Do While Not updated
            Dim currentList As ImmutableList(Of Integer) = Nothing
            If structureObjectIDs_UCS.TryGetValue(structureId, currentList) Then
                Dim newList As ImmutableList(Of Integer) = currentList.Add(key)
                updated = structureObjectIDs_UCS.TryUpdate(structureId, newList, currentList)
            Else
                Dim newList As ImmutableList(Of Integer) = ImmutableList.Create(key)
                updated = structureObjectIDs_UCS.TryAdd(structureId, newList)
            End If
        Loop
        Return key
    End Function













    Public uniqId As Integer = 0
    Function GetNextUniqId() As Integer
        Return Interlocked.Increment(uniqId)
    End Function


    'find 2.5                Edit 2.4

    ' Despite its name, this looks the number up in objectDictionary, which is keyed by UniqIdentifier:
    ' it finds an object by its unique id, not by its structure id. Plugins rely on that; keep it so.
    Public Function GetMyObjectByStructureId(structureId As Integer) As MyObject
        Dim obj As MyObject = Nothing
        objectDictionary.TryGetValue(structureId, obj)
        Return obj
    End Function




    Function CalculateFastDistance(point1 As (Integer, Integer, Integer), point2 As (Integer, Integer, Integer)) As Single
        Dim v1 As New Vector3(point1.Item1, point1.Item2, point1.Item3)
        Dim v2 As New Vector3(point2.Item1, point2.Item2, point2.Item3)
        Dim diff As Vector3 = Vector3.Subtract(v2, v1)
        Return diff.Length()
    End Function




























    ' ═══════════════════════════════════════════════════════════════════════════
    ' OBSERVER VECTOR DATA — 
    ' ═══════════════════════════════════════════════════════════════════════════
    Public observerVectorData As New Dictionary(Of String, Object) From {
    {"Vector", Nothing},
    {"Magnitude", Nothing},
    {"UnitVector", Nothing},
    {"FromPoint", Nothing},
    {"ToPoint", Nothing}}
    ' Method to compute and store all vector info
    Sub UpdateObserverVectorData(fromPoint As (Integer, Integer, Integer), toPointStr As String)
        If String.IsNullOrWhiteSpace(toPointStr) Then
            observerVectorData("Vector") = Nothing
            observerVectorData("Magnitude") = Nothing
            observerVectorData("UnitVector") = Nothing
            observerVectorData("FromPoint") = Nothing
            observerVectorData("ToPoint") = Nothing
            Exit Sub
        End If
        Dim parts = toPointStr.Split(","c)
        If parts.Length <> 3 Then Exit Sub
        Dim toX, toY, toZ As Double
        If Not Double.TryParse(parts(0), Globalization.NumberStyles.Any, Globalization.CultureInfo.InvariantCulture, toX) Then Exit Sub
        If Not Double.TryParse(parts(1), Globalization.NumberStyles.Any, Globalization.CultureInfo.InvariantCulture, toY) Then Exit Sub
        If Not Double.TryParse(parts(2), Globalization.NumberStyles.Any, Globalization.CultureInfo.InvariantCulture, toZ) Then Exit Sub

        Dim toInt = (CInt(Math.Round(toX)), CInt(Math.Round(toY)), CInt(Math.Round(toZ)))
        Dim vector = New Vector3D(toX - fromPoint.Item1, toY - fromPoint.Item2, toZ - fromPoint.Item3)
        Dim magTuple = vector.ToTuple()
        Dim magnitude As Double = Math.Sqrt(magTuple.x * magTuple.x + magTuple.y * magTuple.y + magTuple.z * magTuple.z)
        Dim unitVector As Vector3D = If(magnitude > 0, New Vector3D(magTuple.x / magnitude, magTuple.y / magnitude, magTuple.z / magnitude), New Vector3D(0, 0, 0))

        observerVectorData("Vector") = vector
        observerVectorData("Magnitude") = magnitude
        observerVectorData("UnitVector") = unitVector
        observerVectorData("FromPoint") = fromPoint
        observerVectorData("ToPoint") = toInt
    End Sub


    Class Vector3D
        Private ReadOnly x As Double
        Private ReadOnly y As Double
        Private ReadOnly z As Double
        Sub New(nx As Double, ny As Double, nz As Double)
            x = nx
            y = ny
            z = nz
        End Sub
        Public Function Dot(rhs As Vector3D) As Double
            Return x * rhs.x + y * rhs.y + z * rhs.z
        End Function
        Public Shared Operator +(ByVal a As Vector3D, ByVal b As Vector3D) As Vector3D
            Return New Vector3D(a.x + b.x, a.y + b.y, a.z + b.z)
        End Operator
        Public Shared Operator -(ByVal a As Vector3D, ByVal b As Vector3D) As Vector3D
            Return New Vector3D(a.x - b.x, a.y - b.y, a.z - b.z)
        End Operator
        Public Shared Operator *(ByVal a As Vector3D, ByVal b As Double) As Vector3D
            Return New Vector3D(a.x * b, a.y * b, a.z * b)
        End Operator
        Public Overrides Function ToString() As String
            Return String.Format("{0:F}, {1:F}, {2:F}", x, y, z)
        End Function
        Public Function ToIntTuple() As (Integer, Integer, Integer)
            Return (CInt(Fix(x)), CInt(Fix(y)), CInt(Fix(z)))
        End Function
        Public Function ToTuple() As (x As Double, y As Double, z As Double)
            Return (Math.Round(x, 2), Math.Round(y, 2), Math.Round(z, 2))
        End Function
    End Class

    Public Class PanelBounds
        Private ReadOnly _precalculatedBounds As Dictionary(Of PanelType, (Integer, Integer, Integer, Integer, Integer, Integer))

        Public Sub New()
            _precalculatedBounds = New Dictionary(Of PanelType, (Integer, Integer, Integer, Integer, Integer, Integer))()
            For Each panel In panelData.panelsArray
                _precalculatedBounds.Add(panel.PanelType, CalculateMinMaxBounds(panel.Item2, panel.Item3))
            Next
        End Sub

        Private Function CalculateMinMaxBounds(corner1 As (Integer, Integer, Integer), corner2 As (Integer, Integer, Integer)) As (Integer, Integer, Integer, Integer, Integer, Integer)
            Dim minX As Integer = Math.Min(corner1.Item1, corner2.Item1)
            Dim maxX As Integer = Math.Max(corner1.Item1, corner2.Item1)
            Dim minY As Integer = Math.Min(corner1.Item2, corner2.Item2)
            Dim maxY As Integer = Math.Max(corner1.Item2, corner2.Item2)
            Dim minZ As Integer = Math.Min(corner1.Item3, corner2.Item3)
            Dim maxZ As Integer = Math.Max(corner1.Item3, corner2.Item3)
            Return (minX, maxX, minY, maxY, minZ, maxZ)
        End Function

        Public Function IsPointWithinPanel(panelType As PanelType, point As (Integer, Integer, Integer)) As Boolean
            If _precalculatedBounds.ContainsKey(panelType) Then
                Dim bounds = _precalculatedBounds(panelType)
                Return (point.Item1 >= bounds.Item1) AndAlso (point.Item1 <= bounds.Item2) AndAlso (point.Item2 >= bounds.Item3) AndAlso (point.Item2 <= bounds.Item4) AndAlso (point.Item3 >= bounds.Item5) AndAlso (point.Item3 <= bounds.Item6)
            Else
                Throw New ArgumentException($"Invalid panel type: {panelType}")
            End If
        End Function
    End Class




#Region "Collision"




    Private Sub RebuildMembershipCaches()
        ' Snapshot each set's triangle ids. This is the only allocating work in the build and it runs
        ' only on frames where a set was added or removed. Enumeration is safe under concurrent mutation;
        ' a change racing this rebuild is picked up on the next version bump.
        cachedSetMembers.Clear()
        For Each kv In triangleGroups
            cachedSetMembers(kv.Key) = kv.Value.ToArray()
        Next
        If cachedSetIds.Length < cachedSetMembers.Count Then
            ReDim cachedSetIds(Math.Max(4, cachedSetMembers.Count) - 1)
        End If
        Dim i As Integer = 0
        For Each kv In cachedSetMembers
            cachedSetIds(i) = kv.Key
            i += 1
        Next
        cachedSetCount = i
        For j As Integer = 0 To cachedSetCount - 1
            allSetIds.TryAdd(cachedSetIds(j), 0)
            triangleSetSortScores.TryAdd(cachedSetIds(j), 0)
        Next
    End Sub



    Private Sub PrepareFrameTrianglesAndScoring()
        ' Rebuild membership caches only when a triangle set was added or removed.
        Dim v As Long = Interlocked.Read(membershipVersion)
        If v <> lastBuiltMembershipVersion Then
            RebuildMembershipCaches()
            lastBuiltMembershipVersion = v
        End If

        ' Decay scores over the cached set ids; clamp at 0. Use TryUpdate so a concurrent
        ' RemoveAllTrianglesInSet on a plugin thread is never resurrected by the indexer.
        For i As Integer = 0 To cachedSetCount - 1
            Dim setId As Integer = cachedSetIds(i)
            Dim oldVal As Integer
            If triangleSetSortScores.TryGetValue(setId, oldVal) Then
                triangleSetSortScores.TryUpdate(setId, Math.Max(0, oldVal - SCORE_DECAY_PER_FRAME), oldVal)
            End If
        Next


        ' Frame-local score view. Iterating triangleSetSortScores preserves the prior tie ordering.
        sortScoresBuffer.Clear()
        sortedSetIdsBuffer.Clear()
        For Each kvp In triangleSetSortScores
            sortScoresBuffer(kvp.Key) = kvp.Value
        Next

        ' Push sets that did not block last frame to the bottom. hotMark(setId)=hotGen marks a blocker;
        ' anything not marked in the current generation is cold.
        Dim g As Integer = hotGen
        For i As Integer = 0 To cachedSetCount - 1
            Dim setId As Integer = cachedSetIds(i)
            Dim mk As Integer
            If Not (hotMark.TryGetValue(setId, mk) AndAlso mk = g) Then
                sortScoresBuffer(setId) = Integer.MinValue
            End If
        Next

        For Each kvp In sortScoresBuffer
            sortedSetIdsBuffer.Add(kvp.Key)
        Next
        sortedSetIdsBuffer.Sort(Function(a, b)
                                    Return sortScoresBuffer(b).CompareTo(sortScoresBuffer(a))
                                End Function)

        ' Live ordered view for the (currently disabled) debug overlay; valid only within this frame.
        pregeneratedSortedSetIds = sortedSetIdsBuffer

        ' Fill the reused buffer in score order with fresh AABBs. Headroom absorbs triangles added on
        ' another thread between sizing and fill; an overflow triangle is taken on the next frame.
        Dim needed As Integer = trianglesById.Count + 16
        If frameTriangles.Length < needed Then
            Dim newCap As Integer = Math.Max(needed, Math.Max(4, frameTriangles.Length * 2))
            ReDim frameTriangles(newCap - 1)
        End If

        Dim idx As Integer = 0
        For Each setId In sortedSetIdsBuffer
            Dim members As Integer() = Nothing
            If cachedSetMembers.TryGetValue(setId, members) Then
                For j As Integer = 0 To members.Length - 1
                    Dim tri As Triangle
                    If idx < frameTriangles.Length AndAlso trianglesById.TryGetValue(members(j), tri) Then
                        frameTriangles(idx) = New FrameTriangle(tri)
                        idx += 1
                    End If
                Next
            End If
        Next
        frameTriangleCount = idx

        ' Advance the hot generation instead of clearing a ConcurrentDictionary every frame.
        hotGen += 1
    End Sub

    ' Clears the legacy hotSetIds. Hot tracking now lives in hotMark/hotGen, so this clear no longer
    ' affects which sets sort hot. Retained until external callers are confirmed; safe to remove if none.
    Public Sub BeginFrameScoring()
        hotSetIds.Clear()
    End Sub

    ' Returns the live per-frame order buffer (same reference as sortedSetIdsBuffer). Read it within the
    ' current frame only; it is cleared and refilled on the next prep. Do not retain it across frames.
    Public Function GetSortedSetIdsForFrame() As List(Of Integer)
        Return pregeneratedSortedSetIds
    End Function

    Public Sub EndOfFrameCleanup()
        hotSetIds.Clear()
    End Sub

    ' Ceiling for accumulated triangle-set sort scores. Stays well below Integer.MaxValue so checked
    ' VB.NET Integer addition can never throw OverflowException and wedge ProcessData on empty deltas.
    Private Const MAX_TRIANGLE_SET_SCORE As Integer = 1000000000

    ' Per-frame block-count accumulator populated by Parallel.For localFinally and drained once on the
    ' single frame thread in ApplyFrameTriangleBlockScores.
    Private frameBlockCounts As New Dictionary(Of Integer, Long)()
    Private ReadOnly frameBlockMergeLock As New Object()

    ' Runs once per worker thread at the end of each Parallel.For pass.
    Private Sub MergeLocalBlockCounts(localCounts As Dictionary(Of Integer, Integer))
        If localCounts.Count = 0 Then Return
        SyncLock frameBlockMergeLock
            For Each kvp In localCounts
                Dim prev As Long = 0
                frameBlockCounts.TryGetValue(kvp.Key, prev)
                frameBlockCounts(kvp.Key) = prev + kvp.Value
            Next
        End SyncLock
    End Sub

    ' Applies this frame's aggregated block counts to triangleSetSortScores (clamped) and stamps
    ' hotMark(setId)=hotGen on the single frame thread after both WCS and UCS Parallel.For passes.
    Private Sub ApplyFrameTriangleBlockScores()
        If frameBlockCounts.Count = 0 Then Return

        Dim bump As Long = Math.Max(0, SCORE_BUMP_ON_BLOCK)
        For Each kvp In frameBlockCounts
            Dim setId As Integer = kvp.Key
            Dim hits As Long = kvp.Value

            Dim delta As Long
            If bump = 0 OrElse hits <= 0 Then
                delta = 0
            ElseIf hits >= CLng(MAX_TRIANGLE_SET_SCORE) \ bump Then
                delta = MAX_TRIANGLE_SET_SCORE
            Else
                delta = hits * bump
            End If

            Dim current As Integer = 0
            If triangleSetSortScores.TryGetValue(setId, current) Then
                Dim nextScore As Long = CLng(current) + delta
                If nextScore > MAX_TRIANGLE_SET_SCORE Then nextScore = MAX_TRIANGLE_SET_SCORE
                If nextScore < 0 Then nextScore = 0
                If triangleSetSortScores.TryUpdate(setId, CInt(nextScore), current) Then
                    hotMark(setId) = hotGen
                End If
            End If
        Next
    End Sub






















    ' ═══════════════════════════════════════════════════════════════════════════
    ' RAY OCCLUSION
    ' Iterates frameTriangles[0, frameTriangleCount), choosing the WCS or UCS ray per triangle's
    ' IsUCS flag. First hit returns, so order is order-independent: set ordering affects speed, not result.
    ' ═══════════════════════════════════════════════════════════════════════════


    ' Build (PrepareFrameTrianglesAndScoring) always completes before this runs in the same
    ' ProcessData call, so the buffer and count are stable during consumption.
    Private Function IsRayBlocked(obsWCS As (Double, Double, Double),
                              targetWCS As (Double, Double, Double),
                              obsUCS As (Double, Double, Double),
                              localBlockCounts As Dictionary(Of Integer, Integer)) As Boolean
        Dim tris = frameTriangles
        Dim count As Integer = frameTriangleCount
        If count = 0 Then Return False

        Dim dirWCS = (targetWCS.Item1 - obsWCS.Item1, targetWCS.Item2 - obsWCS.Item2, targetWCS.Item3 - obsWCS.Item3)
        Dim lenWCS = Math.Sqrt(dirWCS.Item1 * dirWCS.Item1 + dirWCS.Item2 * dirWCS.Item2 + dirWCS.Item3 * dirWCS.Item3)

        Dim targetUCS = CurrentUCS.ToUCS(targetWCS)
        Dim dirUCS = (targetUCS.Item1 - obsUCS.Item1, targetUCS.Item2 - obsUCS.Item2, targetUCS.Item3 - obsUCS.Item3)
        Dim lenUCS = Math.Sqrt(dirUCS.Item1 * dirUCS.Item1 + dirUCS.Item2 * dirUCS.Item2 + dirUCS.Item3 * dirUCS.Item3)

        For i = 0 To count - 1
            Dim ft = tris(i)
            Dim obs, dir As (Double, Double, Double)
            Dim rayLen As Double

            If ft.Tri.IsUCS Then
                obs = obsUCS : dir = dirUCS : rayLen = lenUCS
            Else
                obs = obsWCS : dir = dirWCS : rayLen = lenWCS
            End If

            If Not RayIntersectsAABB(obs, dir, (ft.MinX, ft.MinY, ft.MinZ), (ft.MaxX, ft.MaxY, ft.MaxZ)) Then
                Continue For
            End If

            If RayIntersectsTriangle(obs, dir, rayLen, ft.Tri) Then
                Dim setId As Integer = ft.Tri.TriangleSetId
                Dim prevHits As Integer = 0
                localBlockCounts.TryGetValue(setId, prevHits)
                localBlockCounts(setId) = prevHits + 1
                Return True
            End If
        Next
        Return False
    End Function


    ' Möller–Trumbore ray-triangle intersection — 
    Private Function RayIntersectsTriangle(obs As (Double, Double, Double), dir As (Double, Double, Double),
                                           len As Double, tri As Triangle) As Boolean
        If len = 0 Then Return False
        Dim dirNorm = (dir.Item1 / len, dir.Item2 / len, dir.Item3 / len)
        Dim v0 = tri.A
        Dim v1 = tri.B
        Dim v2 = tri.C
        Dim eps = 0.00001

        Dim edge1 = (v1.Item1 - v0.Item1, v1.Item2 - v0.Item2, v1.Item3 - v0.Item3)
        Dim edge2 = (v2.Item1 - v0.Item1, v2.Item2 - v0.Item2, v2.Item3 - v0.Item3)
        Dim h = Cross(dirNorm, edge2)
        Dim a = Dot(edge1, h)
        If Math.Abs(a) < eps Then Return False
        Dim f = 1.0 / a
        Dim s = (obs.Item1 - v0.Item1, obs.Item2 - v0.Item2, obs.Item3 - v0.Item3)
        Dim u = f * Dot(s, h)
        If u < 0.0 Or u > 1.0 Then Return False
        Dim q = Cross(s, edge1)
        Dim v = f * Dot(dirNorm, q)
        If v < 0.0 Or (u + v) > 1.0 Then Return False
        Dim t = f * Dot(edge2, q)
        If t > eps And t < len - eps Then Return True
        Return False
    End Function

    ' Fast Ray-AABB intersection using slab method — clamped to segment [0, 1] (observer to target)
    ' so triangles behind the observer (t < 0) or beyond the target (t > 1) are culled before Möller-Trumbore.
    Private Function RayIntersectsAABB(rayOrigin As (Double, Double, Double), rayDir As (Double, Double, Double),
                                       min As (Double, Double, Double), max As (Double, Double, Double)) As Boolean
        Dim tmin As Double = 0.0
        Dim tmax As Double = 1.0


        For i As Integer = 0 To 2
            Dim origin As Double, dir As Double, bmin As Double, bmax As Double
            If i = 0 Then
                origin = rayOrigin.Item1 : dir = rayDir.Item1 : bmin = min.Item1 : bmax = max.Item1
            ElseIf i = 1 Then
                origin = rayOrigin.Item2 : dir = rayDir.Item2 : bmin = min.Item2 : bmax = max.Item2
            Else
                origin = rayOrigin.Item3 : dir = rayDir.Item3 : bmin = min.Item3 : bmax = max.Item3
            End If

            If Math.Abs(dir) < 0.00000001 Then
                If origin < bmin OrElse origin > bmax Then Return False
            Else
                Dim invD = 1.0 / dir
                Dim t0 = (bmin - origin) * invD
                Dim t1 = (bmax - origin) * invD
                If t0 > t1 Then
                    Dim tmp = t0 : t0 = t1 : t1 = tmp
                End If
                tmin = Math.Max(tmin, t0)
                tmax = Math.Min(tmax, t1)
                If tmax < tmin Then Return False
            End If
        Next
        Return True
    End Function

    Private Function Dot(a As (Double, Double, Double), b As (Double, Double, Double)) As Double
        Return a.Item1 * b.Item1 + a.Item2 * b.Item2 + a.Item3 * b.Item3
    End Function

    Private Function Cross(a As (Double, Double, Double), b As (Double, Double, Double)) As (Double, Double, Double)
        Return (a.Item2 * b.Item3 - a.Item3 * b.Item2,
                a.Item3 * b.Item1 - a.Item1 * b.Item3,
                a.Item1 * b.Item2 - a.Item2 * b.Item1)
    End Function


















    ' ═══════════════════════════════════════════════════════════════════════════
    ' TRIANGLE STRUCTURE — 
    ' ═══════════════════════════════════════════════════════════════════════════

    Public Structure Triangle
        Public A As (Double, Double, Double)
        Public B As (Double, Double, Double)
        Public C As (Double, Double, Double)
        Public TriangleSetId As Integer
        Public TriangleId As Integer
        Public IsUCS As Boolean ' coordinate system ownership

        Public Sub New(ax As Double, ay As Double, az As Double,
                       bx As Double, by As Double, bz As Double,
                       cx As Double, cy As Double, cz As Double,
                       setId As Integer, triangleId As Integer,
                       isUcs As Boolean)
            A = (ax, ay, az)
            B = (bx, by, bz)
            C = (cx, cy, cz)
            TriangleSetId = setId
            Me.TriangleId = triangleId
            Me.IsUCS = isUcs
        End Sub
    End Structure

    ' Startup score seeding only. Does not seed the membership caches; those rebuild lazily on the first
    ' frame because lastBuiltMembershipVersion starts invalid.
    Public Sub InitializeSortedSetIds()
        triangleSetSortScores.Clear()
        For Each setId In triangleGroups.Keys
            triangleSetSortScores.TryAdd(setId, 0)
        Next
    End Sub


    ' One of the two membership mutators: bumps membershipVersion only when a set was actually removed,
    ' so the build's per-set caches rebuild. Any new removal path must bump the version too.
    Public Sub RemoveAllTrianglesInSet(setId As Integer)
        Dim bag As ConcurrentBag(Of Integer) = Nothing
        Dim removed As Boolean = False
        If triangleGroups.TryRemove(setId, bag) Then
            For Each triangleId In bag
                trianglesById.TryRemove(triangleId, Nothing)
            Next
            removed = True
        End If

        Dim dummyByte As Byte
        Dim dummyInt As Integer

        sortedSetIds.TryRemove(setId, dummyByte)
        allSetIds.TryRemove(setId, dummyByte)
        triangleSetSortScores.TryRemove(setId, dummyInt)
        hotMark.TryRemove(setId, dummyInt)

        If removed Then Interlocked.Increment(membershipVersion)
    End Sub


    ' ═══════════════════════════════════════════════════════════════════════════
    ' TRIANGLE API — 
    ' ═══════════════════════════════════════════════════════════════════════════

    ' Add WCS triangle — backward compatible
    Public Function AddTriangle(
        ax As Double, ay As Double, az As Double,
        bx As Double, by As Double, bz As Double,
        cx As Double, cy As Double, cz As Double,
        setId As Integer) As Integer

        Return AddTriangleInternal(ax, ay, az, bx, by, bz, cx, cy, cz, setId, False)
    End Function

    ' Add UCS triangle — 
    Public Function AddTriangle_UCS(
        ax As Double, ay As Double, az As Double,
        bx As Double, by As Double, bz As Double,
        cx As Double, cy As Double, cz As Double,
        setId As Integer) As Integer

        Return AddTriangleInternal(ax, ay, az, bx, by, bz, cx, cy, cz, setId, True)
    End Function

    ' Internal add path (AddTriangle and AddTriangle_UCS both route here). One of the two membership
    ' mutators: it MUST bump membershipVersion, or the build's per-set caches go stale and occlusion
    ' silently leaks. Any new add path must do the same.
    Private Function AddTriangleInternal(
    ax As Double, ay As Double, az As Double,
    bx As Double, by As Double, bz As Double,
    cx As Double, cy As Double, cz As Double,
    setId As Integer, isUcs As Boolean) As Integer

        Dim triangleId As Integer = GetNextUniqId()
        Dim t As New Triangle(ax, ay, az, bx, by, bz, cx, cy, cz, setId, triangleId, isUcs)
        trianglesById.TryAdd(triangleId, t)

        Dim bag As ConcurrentBag(Of Integer) = Nothing
        If Not triangleGroups.TryGetValue(setId, bag) Then
            bag = New ConcurrentBag(Of Integer)()
            triangleGroups.TryAdd(setId, bag)
        End If
        bag.Add(triangleId)

        allSetIds.TryAdd(setId, 0)
        triangleSetSortScores.TryAdd(setId, 0)
        sortedSetIds.TryAdd(setId, 0)

        Interlocked.Increment(membershipVersion)
        Return triangleId
    End Function








































    Public Function GetCellFromWorld(panelData As PanelDataManager, x As Integer, y As Integer, z As Integer) As (Found As Boolean, Panel As PanelType, Row As Integer, Col As Integer)

        Dim searchKey As (Integer, Integer, Integer) = (x, y, z)
        Dim result As (PanelType, Integer, Integer)

        If panelData.MasterGridLookup.TryGetValue(searchKey, result) Then
            ' Return True and the found data in one Tuple
            Return (True, result.Item1, result.Item2, result.Item3)
        End If

        ' Return False if not found
        Return (False, Nothing, 0, 0)
    End Function






    ' Field to hold the EventAggregator instance
    Private _eventAggregator As Object = Nothing
    Private _eventAggregatorAcquired As Boolean = False

    ' Acquire EventAggregator once, stops trying after success
    Private Sub TryAcquireEventAggregator()
        If _eventAggregatorAcquired Then Return
        _eventAggregator = PluginHub.Fetch(Of Object)("EventAggregator")
        If _eventAggregator IsNot Nothing Then
            _eventAggregatorAcquired = True
        End If
    End Sub

    ' Helper for invoking EventAggregator methods
    Private Function CallEventAggregator(methodName As String, ParamArray args() As Object) As Object
        If _eventAggregator Is Nothing Then Return Nothing

        Dim mi = _eventAggregator.GetType().GetMethod(methodName)
        If mi IsNot Nothing Then
            Return mi.Invoke(_eventAggregator, args)
        Else
            Console.WriteLine("Method '" & methodName & "' not found on EventAggregator.")
            Return Nothing
        End If
    End Function





    ' Helper: Euclidean distance in 3D
    Private Function Distance3D(a As (Long, Long, Long), b As (Long, Long, Long)) As Double
        Dim dx = CDbl(a.Item1 - b.Item1)
        Dim dy = CDbl(a.Item2 - b.Item2)
        Dim dz = CDbl(a.Item3 - b.Item3)
        Return Math.Sqrt(dx * dx + dy * dy + dz * dz)
    End Function


    Public Sub ThinEvenSpatiallyAdaptiveAuto(
    ByRef sourceDict As ConcurrentDictionary(Of Integer, MyObject), ' Original object collection to be thinned
    ByRef destDict As ConcurrentDictionary(Of Integer, MyObject),   ' Storage for removed objects
    numToLeave As Integer,                                          ' Target number of objects to retain
    observer As (Integer, Integer, Integer),                        ' Reference point for distance calculations
    keepRadius As Double,                                           ' Distance threshold for automatic preservation
    Optional numBands As Integer = 10,                              ' Number of distance-based grouping bands
    Optional closeBiasExponent As Double = 1.5                      ' Weighting factor for proximity-based selection
)



        'DumpThinEvenSpatiallyAdaptiveAutoSignatureRequirements(
        '    sourceDict:=sourceDict,
        '    destDict:=destDict,
        '    numToLeave:=numToLeave,
        '    observer:=observer,
        '    keepRadius:=keepRadius,
        '    numBands:=numBands,
        '    closeBiasExponent:=closeBiasExponent
        ')



        If sourceDict.Count <= numToLeave OrElse numToLeave <= 0 Then Exit Sub

        Dim keys() As Integer = sourceDict.Keys.ToArray()
        If keys.Length = 0 Then Exit Sub

        ' 1. Calculate distances and assign bands
        Dim dists(keys.Length - 1) As Double
        Dim minDist As Double = Double.MaxValue
        Dim maxDist As Double = Double.MinValue
        For i = 0 To keys.Length - 1
            Dim obj As MyObject = sourceDict(keys(i))
            Dim d = Distance3D((CLng(obj.Location.X), CLng(obj.Location.Y), CLng(obj.Location.Z)), (CLng(observer.Item1), CLng(observer.Item2), CLng(observer.Item3)))
            dists(i) = d
            If d > keepRadius Then
                If d < minDist Then minDist = d
                If d > maxDist Then maxDist = d
            End If
        Next
        If minDist = Double.MaxValue Then minDist = keepRadius
        If maxDist = Double.MinValue Then maxDist = keepRadius + 1

        ' 2. Allocate objects to bands and record stats per band
        Dim bands(numBands - 1) As List(Of Integer)
        Dim bandCounts(numBands - 1) As Long
        Dim bandMinX(numBands - 1), bandMaxX(numBands - 1), bandMinY(numBands - 1), bandMaxY(numBands - 1), bandMinZ(numBands - 1), bandMaxZ(numBands - 1) As Long
        Dim bandFirst(numBands - 1) As Boolean
        For i = 0 To numBands - 1 : bands(i) = New List(Of Integer) : bandFirst(i) = True : Next

        For i = 0 To keys.Length - 1
            Dim d = dists(i)
            Dim bandIdx As Integer
            If d <= keepRadius Then
                bandIdx = 0
            Else
                bandIdx = 1 + CInt(Math.Floor((d - keepRadius) / Math.Max(1, (maxDist - keepRadius) / (numBands - 1))))
                If bandIdx >= numBands Then bandIdx = numBands - 1
            End If
            bands(bandIdx).Add(keys(i))
            bandCounts(bandIdx) += 1

            Dim obj As MyObject = sourceDict(keys(i))
            Dim x As Long = CLng(obj.Location.X)
            Dim y As Long = CLng(obj.Location.Y)
            Dim z As Long = CLng(obj.Location.Z)
            If bandFirst(bandIdx) Then
                bandMinX(bandIdx) = x : bandMaxX(bandIdx) = x
                bandMinY(bandIdx) = y : bandMaxY(bandIdx) = y
                bandMinZ(bandIdx) = z : bandMaxZ(bandIdx) = z
                bandFirst(bandIdx) = False
            Else
                If x < bandMinX(bandIdx) Then bandMinX(bandIdx) = x
                If x > bandMaxX(bandIdx) Then bandMaxX(bandIdx) = x
                If y < bandMinY(bandIdx) Then bandMinY(bandIdx) = y
                If y > bandMaxY(bandIdx) Then bandMaxY(bandIdx) = y
                If z < bandMinZ(bandIdx) Then bandMinZ(bandIdx) = z
                If z > bandMaxZ(bandIdx) Then bandMaxZ(bandIdx) = z
            End If
        Next

        ' 3. Compute "close-biased" weights per band (exponent >1 = more up close)
        Dim weights(numBands - 1) As Double
        Dim totalWeight As Double = 0
        For i = 0 To numBands - 1
            weights(i) = Math.Pow((numBands - i) / numBands, closeBiasExponent)
            totalWeight += weights(i) * bandCounts(i)
        Next

        ' 4. Allocate keep count per band
        Dim keepPerBand(numBands - 1) As Integer
        Dim assignedSoFar As Long = 0
        For i = 0 To numBands - 1
            If bandCounts(i) = 0 Then
                keepPerBand(i) = 0
            Else
                Dim rawKeep As Double = (weights(i) * bandCounts(i) / totalWeight) * numToLeave
                If rawKeep > Integer.MaxValue Then
                    keepPerBand(i) = Integer.MaxValue
                ElseIf rawKeep < 0 Then
                    keepPerBand(i) = 0
                Else
                    keepPerBand(i) = CInt(Math.Round(rawKeep))
                End If
            End If
            assignedSoFar += keepPerBand(i)
        Next
        ' Fix for rounding errors
        While assignedSoFar < numToLeave
            Dim maxIdx As Integer = Array.IndexOf(keepPerBand, keepPerBand.Max())
            If maxIdx = -1 Then Exit While
            keepPerBand(maxIdx) += 1
            assignedSoFar += 1
        End While
        While assignedSoFar > numToLeave
            Dim lastNonzero As Integer = Array.FindLastIndex(keepPerBand, Function(x) x > 0)
            If lastNonzero = -1 Then Exit While
            keepPerBand(lastNonzero) -= 1
            assignedSoFar -= 1
        End While

        ' 5. For each band, set grid size so nCells ≈ keepPerBand(i), then use that for binning
        Dim keepSet As New HashSet(Of Integer)
        Dim rnd As New Random()
        For bandIdx = 0 To numBands - 1
            Dim bandKeys = bands(bandIdx)
            If bandCounts(bandIdx) = 0 Then Continue For

            If bandIdx = 0 Then
                ' Always keep all in keepRadius
                For Each k In bandKeys
                    keepSet.Add(k)
                Next
            Else
                ' Compute bounding box for this band
                Dim dx As Long = Math.Max(1, bandMaxX(bandIdx) - bandMinX(bandIdx) + 1)
                Dim dy As Long = Math.Max(1, bandMaxY(bandIdx) - bandMinY(bandIdx) + 1)
                Dim dz As Long = Math.Max(1, bandMaxZ(bandIdx) - bandMinZ(bandIdx) + 1)
                Dim volume As Double = 1.0
                Try
                    volume = CDbl(dx) * CDbl(dy) * CDbl(dz)
                Catch ex As OverflowException
                    volume = Double.MaxValue
                End Try
                Dim targetCells As Double = Math.Max(1, keepPerBand(bandIdx))
                Dim gridSize As Double = Math.Max(1.0, Math.Pow(volume / targetCells, 1.0 / 3.0))

                ' Bin objects in this band by this grid
                Dim gridDict As New Dictionary(Of Tuple(Of Integer, Integer, Integer), List(Of Integer))()
                For Each idx In bandKeys
                    Dim obj As MyObject = sourceDict(idx)
                    ' Use Double for arithmetic, clamp to Int32 range
                    Dim xBin As Integer, yBin As Integer, zBin As Integer
                    Try
                        xBin = CInt(Math.Max(Integer.MinValue, Math.Min(Integer.MaxValue, Math.Floor((CDbl(obj.Location.X) - CDbl(bandMinX(bandIdx))) / gridSize))))
                        yBin = CInt(Math.Max(Integer.MinValue, Math.Min(Integer.MaxValue, Math.Floor((CDbl(obj.Location.Y) - CDbl(bandMinY(bandIdx))) / gridSize))))
                        zBin = CInt(Math.Max(Integer.MinValue, Math.Min(Integer.MaxValue, Math.Floor((CDbl(obj.Location.Z) - CDbl(bandMinZ(bandIdx))) / gridSize))))
                    Catch ex As OverflowException
                        xBin = 0 : yBin = 0 : zBin = 0
                    End Try
                    Dim cell = Tuple.Create(xBin, yBin, zBin)
                    If Not gridDict.ContainsKey(cell) Then gridDict.Add(cell, New List(Of Integer))
                    gridDict(cell).Add(idx)
                Next

                ' Randomize cells and pick one per cell, up to keepPerBand(bandIdx)
                Dim cellKeys As List(Of Tuple(Of Integer, Integer, Integer)) = New List(Of Tuple(Of Integer, Integer, Integer))(gridDict.Keys)
                Dim shuffledCells As New List(Of Tuple(Of Integer, Integer, Integer))
                While cellKeys.Count > 0
                    Dim ci As Integer = rnd.Next(cellKeys.Count)
                    shuffledCells.Add(cellKeys(ci))
                    cellKeys.RemoveAt(ci)
                End While
                Dim bandKeep As Integer = keepPerBand(bandIdx)
                Dim added As Integer = 0
                For Each cell In shuffledCells
                    If added >= bandKeep Then Exit For
                    keepSet.Add(gridDict(cell)(0))
                    added += 1
                Next
                ' If not enough, fill randomly from remaining in band
                If added < bandKeep Then
                    Dim notKept As New List(Of Integer)
                    For Each idx In bandKeys
                        If Not keepSet.Contains(idx) Then notKept.Add(idx)
                    Next
                    While added < bandKeep AndAlso notKept.Count > 0
                        Dim idx2 As Integer = rnd.Next(notKept.Count)
                        keepSet.Add(notKept(idx2))
                        notKept.RemoveAt(idx2)
                        added += 1
                    End While
                End If
            End If
        Next

        For i = 0 To keys.Length - 1
            Dim k As Integer = keys(i)
            If Not keepSet.Contains(k) Then
                Dim removed As MyObject = Nothing
                sourceDict.TryRemove(k, removed)
                ' Do not add to destDict
            End If
        Next

    End Sub





    Public Sub HandleMCCommand(apiImpl As ICurrentApi,
                           pluginManager As PluginManager,
                           marginMgr As Margins.MarginManager)

        Dim pluginOrKeyword As String = Nothing

        If Not IniManager.TryGetPluginForCommand(mccommand, pluginOrKeyword) Then
            ' Unknown command; user hasn't defined it in [Commands]
            Exit Sub
        End If

        Select Case pluginOrKeyword
            Case "_builtin_list_plugins"
                pluginManager.ListAvailablePlugins()
                Exit Sub

            Case "_builtin_list_margins"
                PrintAllMargins(marginMgr)
                Exit Sub

                'Case "_builtin_run_cube"
                'pluginManager.RunPluginByNameOnThread("Satellite Cubes Plugin", apiImpl)

                'Thread.Sleep(500)
                'Console.WriteLine(objectDictionary.Count)
                'ThinEvenSpatiallyAdaptiveAuto(objectDictionary, Nothing, 30000, userCoordinates, 200, 20, 1.5)
                'Console.WriteLine(objectDictionary.Count)
                'Console.WriteLine("ini builtin")

            Case Else
                ' Treat as plugin name (must match PluginMetadata.Name)
                pluginManager.RunPluginByNameOnThread(pluginOrKeyword, apiImpl)
        End Select
    End Sub





    ' Bresenham's 3D line algorithm: returns all integer points between (x0,y0,z0) and (x1,y1,z1)
    Function Bresenham3D(startX As Integer, startY As Integer, startZ As Integer, endX As Integer, endY As Integer, endZ As Integer) As List(Of (Integer, Integer, Integer))
        Dim allPoints As New List(Of (Integer, Integer, Integer))
        Dim distanceToTravelX = Math.Abs(endX - startX)
        Dim distanceToTravelY = Math.Abs(endY - startY)
        Dim distanceToTravelZ = Math.Abs(endZ - startZ)
        Dim directionX = If(endX > startX, 1, -1)
        Dim directionY = If(endY > startY, 1, -1)
        Dim directionZ = If(endZ > startZ, 1, -1)
        Dim currentX = startX
        Dim currentY = startY
        Dim currentZ = startZ
        If distanceToTravelX >= distanceToTravelY AndAlso distanceToTravelX >= distanceToTravelZ Then
            Dim stepsNeededToCatchUpY = 2 * distanceToTravelY - distanceToTravelX
            Dim stepsNeededToCatchUpZ = 2 * distanceToTravelZ - distanceToTravelX
            For i = 0 To distanceToTravelX
                allPoints.Add((currentX, currentY, currentZ))
                If stepsNeededToCatchUpY >= 0 Then
                    currentY += directionY
                    stepsNeededToCatchUpY -= 2 * distanceToTravelX
                End If
                If stepsNeededToCatchUpZ >= 0 Then
                    currentZ += directionZ
                    stepsNeededToCatchUpZ -= 2 * distanceToTravelX
                End If
                stepsNeededToCatchUpY += 2 * distanceToTravelY
                stepsNeededToCatchUpZ += 2 * distanceToTravelZ
                currentX += directionX
            Next
        ElseIf distanceToTravelY >= distanceToTravelX AndAlso distanceToTravelY >= distanceToTravelZ Then
            Dim stepsNeededToCatchUpX = 2 * distanceToTravelX - distanceToTravelY
            Dim stepsNeededToCatchUpZ = 2 * distanceToTravelZ - distanceToTravelY
            For i = 0 To distanceToTravelY
                allPoints.Add((currentX, currentY, currentZ))
                If stepsNeededToCatchUpX >= 0 Then
                    currentX += directionX
                    stepsNeededToCatchUpX -= 2 * distanceToTravelY
                End If
                If stepsNeededToCatchUpZ >= 0 Then
                    currentZ += directionZ
                    stepsNeededToCatchUpZ -= 2 * distanceToTravelY
                End If
                stepsNeededToCatchUpX += 2 * distanceToTravelX
                stepsNeededToCatchUpZ += 2 * distanceToTravelZ
                currentY += directionY
            Next

        Else
            Dim stepsNeededToCatchUpY = 2 * distanceToTravelY - distanceToTravelZ
            Dim stepsNeededToCatchUpX = 2 * distanceToTravelX - distanceToTravelZ
            For i = 0 To distanceToTravelZ
                allPoints.Add((currentX, currentY, currentZ))
                If stepsNeededToCatchUpY >= 0 Then
                    currentY += directionY
                    stepsNeededToCatchUpY -= 2 * distanceToTravelZ
                End If
                If stepsNeededToCatchUpX >= 0 Then
                    currentX += directionX
                    stepsNeededToCatchUpX -= 2 * distanceToTravelZ
                End If
                stepsNeededToCatchUpY += 2 * distanceToTravelY
                stepsNeededToCatchUpX += 2 * distanceToTravelX
                currentZ += directionZ
            Next
        End If

        Return allPoints
    End Function





    ' Debug snapshot of sort scores actually used for the current frame's order
    Private sortScoresDebugSnapshot As New Dictionary(Of Integer, Integer)()
    Private hudFrameCounter As Long = 0

    ' --- Debug / instrumentation for triangle sort per frame ---
    Private raysThisFrame As Long = 0
    Private blocksThisFrame As Long = 0
    Private perSetBlocksThisFrame As New Dictionary(Of Integer, Integer)()

    Private Sub RenderTriangleSortDebugOverlay()
        ' -----------------------------------------------------------------------
        ' TRIANGLE SORT DEBUG HUD (lightweight)
        '  - Updates only every N frames to limit overhead.
        '  - Shows just enough to verify the collider / sorter is active.
        ' -----------------------------------------------------------------------

        Const HUD_INTERVAL As Integer = 30 ' adjust as needed
        hudFrameCounter += 1
        If (hudFrameCounter Mod HUD_INTERVAL) <> 0 Then
            Return
        End If

        Const startLeft As Integer = 0
        Const startTop As Integer = 0
        Const topN As Integer = 5

        Try
            ' Snapshot core stats (minimal locking/alloc)
            Dim setCount As Integer = allSetIds.Count
            Dim triangleCount As Integer = trianglesById.Count

            Dim sortedList As List(Of Integer) = GetSortedSetIdsForFrame()
            Dim sortedCount As Integer = If(sortedList Is Nothing, 0, sortedList.Count)

            Dim totalRays As Long = raysThisFrame
            Dim totalBlocks As Long = blocksThisFrame

            Dim lines As New List(Of String)()

            ' Global info (compact but clear)
            lines.Add($"Frame index (processed so far)        : {hudFrameCounter}")
            lines.Add($"Triangle sets currently registered    : {setCount}")
            lines.Add($"Triangles currently registered         : {triangleCount}")
            lines.Add($"Sets included in current sort order    : {sortedCount}")
            lines.Add($"Rays cast during this frame            : {totalRays}")
            lines.Add($"Ray blocks detected this frame         : {totalBlocks}")

            If setCount > 0 Then
                Dim avgTrisPerSet As Double = triangleCount / Math.Max(1.0, CDbl(setCount))
                lines.Add($"Average triangles per set              : {avgTrisPerSet:F2}")
            Else
                lines.Add("Average triangles per set              : n/a")
            End If

            ' Top N sets in current frame order (lightweight view)
            If sortedList IsNot Nothing AndAlso sortedList.Count > 0 Then
                Dim limit As Integer = Math.Min(topN, sortedList.Count)
                lines.Add("Top sets in current sort order (per set line):")
                lines.Add("  Format: SetId | RawScore (accumulated) | TrianglesInSet")

                For i As Integer = 0 To limit - 1
                    Dim setId As Integer = sortedList(i)

                    ' RawScore: live underlying score after this frame's bumps
                    Dim rawScore As Integer = 0
                    triangleSetSortScores.TryGetValue(setId, rawScore)

                    ' Triangle count in set
                    Dim triCountInSet As Integer = 0
                    Dim bag As ConcurrentBag(Of Integer) = Nothing
                    If triangleGroups.TryGetValue(setId, bag) AndAlso bag IsNot Nothing Then
                        triCountInSet = bag.Count
                    End If

                    lines.Add(
                        $"  Set {setId}: RawScore={rawScore} | Tris={triCountInSet}"
                    )
                Next
            Else
                lines.Add("No sorted set order is available for this frame.")
            End If

            ' Pad with blank lines to overwrite any old, longer output
            lines.Add("") : lines.Add("") : lines.Add("")

            ' --- Render to console in a fixed area ---
            Dim originalLeft As Integer
            Dim originalTop As Integer

            Try
                originalLeft = Console.CursorLeft
                originalTop = Console.CursorTop
            Catch
                Return ' No console, skip HUD
            End Try

            Try
                Console.CursorVisible = False
            Catch
            End Try

            For i As Integer = 0 To lines.Count - 1
                Dim lineText As String = lines(i)

                Dim targetTop As Integer = startTop + i
                If targetTop >= Console.BufferHeight Then Exit For

                Console.SetCursorPosition(startLeft, targetTop)

                Dim maxWidth As Integer = Console.WindowWidth - startLeft - 1
                If maxWidth < 0 Then maxWidth = 0

                Dim padded As String
                If lineText.Length > maxWidth AndAlso maxWidth > 0 Then
                    padded = lineText.Substring(0, maxWidth)
                ElseIf maxWidth > 0 Then
                    padded = lineText.PadRight(maxWidth)
                Else
                    padded = lineText
                End If

                Console.Write(padded)
            Next

            Try
                Console.SetCursorPosition(originalLeft, originalTop)
            Catch
            End Try

        Catch
            ' HUD is debug-only; swallow console issues.
        End Try
    End Sub






#End Region






End Module


Public Module PanelHelpers
    ' Returns a tuple: (intersectionsArr, intersectionsValidMask)
    ' intersectionsArr is an array (PanelTypeCount) of Vector3D, intersectionsValidMask as bitmask of valid panels hit.
    Public Function GetHolodecPanelIntersections(
        observer As (Integer, Integer, Integer),
        obj As (Integer, Integer, Integer),
        panelData As PanelDataManager,
        PanelTypeCount As Integer
    ) As (Vector3D(), Integer)
        Dim ox = observer.Item1
        Dim oy = observer.Item2
        Dim oz = observer.Item3
        Dim px = obj.Item1
        Dim py = obj.Item2
        Dim pz = obj.Item3

        Dim zNorth = panelData.North_a.Item3
        Dim zSouth = panelData.South_a.Item3
        Dim xEast = panelData.East_a.Item1
        Dim xWest = panelData.West_a.Item1
        Dim yTop = panelData.Top_a.Item2
        Dim yBottom = panelData.Bottom_a.Item2

        Dim tHits As New List(Of (PanelType, Double))

        If px <> ox Then
            tHits.Add((PanelType.EastPanel, (xEast - ox) / (px - ox)))
            tHits.Add((PanelType.WestPanel, (xWest - ox) / (px - ox)))
        End If
        If py <> oy Then
            tHits.Add((PanelType.TopPanel, (yTop - oy) / (py - oy)))
            tHits.Add((PanelType.BottomPanel, (yBottom - oy) / (py - oy)))
        End If
        If pz <> oz Then
            tHits.Add((PanelType.NorthPanel, (zNorth - oz) / (pz - oz)))
            tHits.Add((PanelType.SouthPanel, (zSouth - oz) / (pz - oz)))
        End If

        Dim validHits = tHits.Where(Function(hit) hit.Item2 >= 0 AndAlso hit.Item2 <= 1).ToList()
        validHits.Sort(Function(a, b) a.Item2.CompareTo(b.Item2))

        If validHits.Count = 0 Then
            Return (New Vector3D(PanelTypeCount - 1) {}, 0)
        End If

        If validHits.Count > 2 Then
            validHits = {validHits(0), validHits(1)}.ToList()
        End If

        Dim intersectionsArr(PanelTypeCount - 1) As Vector3D
        Dim intersectionsValidMask As Integer = 0

        For Each hit In validHits
            Dim t = hit.Item2
            Dim panelType = hit.Item1
            Dim ix = CInt(Math.Round(ox + t * (px - ox)))
            Dim iy = CInt(Math.Round(oy + t * (py - oy)))
            Dim iz = CInt(Math.Round(oz + t * (pz - oz)))
            intersectionsArr(panelType) = New Vector3D(ix, iy, iz)
            intersectionsValidMask = intersectionsValidMask Or (1 << panelType)
        Next

        Return (intersectionsArr, intersectionsValidMask)
    End Function
End Module




#Region "panels"
' Handles all geometry and panel/corner definitions for the cube


Public Class PanelDataManager



    ' The Master Map:
    ' Key = (x, y, z) Coordinate in 3D space
    ' Value = (PanelType, Row, Col)
    Public MasterGridLookup As Dictionary(Of (Integer, Integer, Integer), (PanelType, Integer, Integer))







    ' These arrays describe the panels of the cube as tuples of corner coordinates
    Public panelsArray() As (PanelType As PanelType, FirstTuple As (Integer, Integer, Integer), SecondTuple As (Integer, Integer, Integer))
    Public panelNormalsArray() As (PanelType As PanelType, Normal As (Integer, Integer, Integer), SecondTuple As (Integer, Integer, Integer))
    Public panelName_CornerArray() As (PanelCorner As PanelCorner, Corner As (Integer, Integer, Integer))


    Public ReadOnly Property Center As (Integer, Integer, Integer)
        Get
            Return CenterCoordinates
        End Get
    End Property

    Public PanelInfo As New Dictionary(Of PanelType, Dictionary(Of String, Object)) ' Object because we are storing various types. 

    Public TopPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
    Public BottomPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
    Public NorthPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
    Public SouthPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
    Public EastPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
    Public WestPanelGrid As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))

    ' Cube center coordinates
    Private CenterCoordinates As (centerX As Integer, centerY As Integer, centerZ As Integer)
    ' All cube panel corners
    Public North_a As (Integer, Integer, Integer)
    Public North_b As (Integer, Integer, Integer)
    Public North_c As (Integer, Integer, Integer)
    Public North_d As (Integer, Integer, Integer)
    Public South_a As (Integer, Integer, Integer)
    Public South_b As (Integer, Integer, Integer)
    Public South_c As (Integer, Integer, Integer)
    Public South_d As (Integer, Integer, Integer)
    Public West_a As (Integer, Integer, Integer)
    Public West_b As (Integer, Integer, Integer)
    Public West_c As (Integer, Integer, Integer)
    Public West_d As (Integer, Integer, Integer)
    Public East_a As (Integer, Integer, Integer)
    Public East_b As (Integer, Integer, Integer)
    Public East_c As (Integer, Integer, Integer)
    Public East_d As (Integer, Integer, Integer)
    Public Top_a As (Integer, Integer, Integer)
    Public Top_b As (Integer, Integer, Integer)
    Public Top_c As (Integer, Integer, Integer)
    Public Top_d As (Integer, Integer, Integer)
    Public Bottom_a As (Integer, Integer, Integer)
    Public Bottom_b As (Integer, Integer, Integer)
    Public Bottom_c As (Integer, Integer, Integer)
    Public Bottom_d As (Integer, Integer, Integer)


    Public Sub New()
        Dim centerX As Integer = IniManager.GetSectionInt("CubeCenter", "CenterX", -250)
        Dim centerY As Integer = IniManager.GetSectionInt("CubeCenter", "CenterY", 73)
        Dim centerZ As Integer = IniManager.GetSectionInt("CubeCenter", "CenterZ", -78)

        CenterCoordinates = (centerX, centerY, centerZ)
        populateCorners(CenterCoordinates)
        PrecomputeAllPanelGrids()




        BuildMasterGridLookup()





        PopulatePanelInfo()
    End Sub











    Private Sub BuildMasterGridLookup()
        MasterGridLookup = New Dictionary(Of (Integer, Integer, Integer), (PanelType, Integer, Integer))()

        ' Define all grids in one clean list to avoid repetitive code
        Dim allGrids As New List(Of (PanelType, Dictionary(Of (Integer, Integer), (Integer, Integer, Integer)))) From {
        (PanelType.TopPanel, TopPanelGrid),
        (PanelType.BottomPanel, BottomPanelGrid),
        (PanelType.NorthPanel, NorthPanelGrid),
        (PanelType.SouthPanel, SouthPanelGrid),
        (PanelType.EastPanel, EastPanelGrid),
        (PanelType.WestPanel, WestPanelGrid)
    }

        ' Populate the master dictionary
        For Each mapping In allGrids
            Dim pType = mapping.Item1
            Dim grid = mapping.Item2

            For Each kvp In grid
                ' Key is the World Coordinate, Value is the full cell data
                MasterGridLookup(kvp.Value) = (pType, kvp.Key.Item1, kvp.Key.Item2)
            Next
        Next
    End Sub












    'Public Sub New_old2_()
    '    Dim baseDir As String = AppContext.BaseDirectory
    '    Dim iniPath = Path.Combine(baseDir, "commands.ini")

    '    Dim centerX As Integer = -250 ' these "values" won't get "used" as the program exists if the ini does not exist.
    '    Dim centerY As Integer = 73
    '    Dim centerZ As Integer = -78

    '    If File.Exists(iniPath) Then
    '        Dim inSection As Boolean = False

    '        For Each raw In File.ReadAllLines(iniPath)
    '            Dim line = raw.Trim()

    '            ' Check for section header
    '            If line.StartsWith("[") AndAlso line.EndsWith("]") Then
    '                inSection = line.Equals("[CubeCenter]", StringComparison.OrdinalIgnoreCase)
    '                Continue For
    '            End If

    '            If Not inSection Then Continue For

    '            ' Skip blanks/comments
    '            If line = "" OrElse line.StartsWith(";") OrElse line.StartsWith("#") Then
    '                Continue For
    '            End If

    '            ' Parse Key=Value
    '            Dim eqIndex = line.IndexOf("="c)
    '            If eqIndex > 0 Then
    '                Dim k = line.Substring(0, eqIndex).Trim().ToLower()
    '                Dim v = line.Substring(eqIndex + 1).Trim()

    '                Select Case k
    '                    Case "centerx"
    '                        Integer.TryParse(v, centerX)
    '                    Case "centery"
    '                        Integer.TryParse(v, centerY)
    '                    Case "centerz"
    '                        Integer.TryParse(v, centerZ)
    '                End Select
    '            End If
    '        Next
    '    End If

    '    CenterCoordinates = (centerX, centerY, centerZ)
    '    populateCorners(CenterCoordinates)
    '    PrecomputeAllPanelGrids()
    '    PopulatePanelInfo()
    'End Sub


    'Public Sub New_old_()
    '    ' Prompt user for cube center; used for all panel/corner calculations
    '    Console.Write("Enter the X coordinate of the center (-575 or -250): ")
    '    Dim centerX As Integer = Convert.ToInt32(Console.ReadLine())
    '    Console.Write("Enter the Y coordinate of the center (81 or 73): ")
    '    Dim centerY As Integer = Convert.ToInt32(Console.ReadLine())
    '    Console.Write("Enter the Z coordinate of the center (-512 or -78): ")
    '    Dim centerZ As Integer = Convert.ToInt32(Console.ReadLine())
    '    CenterCoordinates = (centerX, centerY, centerZ)
    '    populateCorners(CenterCoordinates)
    '    PrecomputeAllPanelGrids() ' ^^ call after populateCorners
    '    PopulatePanelInfo() ' ^^ call after PrecomputeAllPanelGrids
    'End Sub

    Private Sub PopulatePanelInfo()
        For Each panel As PanelType In [Enum].GetValues(GetType(PanelType))
            Dim dict As New Dictionary(Of String, Object)()

            dict("PanelName") = panel.ToString()
            dict("FurthestLeftColumn") = GetFurthestLeftColumnIndex(panel)
            dict("FurthestRightColumn") = GetFurthestRightColumnIndex(panel)
            dict("FurthestTopRow") = GetTopmostRowIndex(panel)
            dict("FurthestBottomRow") = GetBottommostRowIndex(panel)
            dict("TotalColumns") = GetFurthestRightColumnIndex(panel) - GetFurthestLeftColumnIndex(panel) + 1
            dict("TotalRows") = GetBottommostRowIndex(panel) - GetTopmostRowIndex(panel) + 1

            ' Cube Face Adjacency Logic:
            ' For the TopPanel and BottomPanel, "above", "below", "left", and "right" are defined
            ' relative to the user standing at the center of that panel:
            ' - On TopPanel, facing NorthPanel: "above" = NorthPanel, "below" = SouthPanel,
            '   "left" = WestPanel, "right" = EastPanel.
            ' - On BottomPanel, facing SouthPanel: "above" = SouthPanel, "below" = NorthPanel,
            '   "left" = WestPanel, "right" = EastPanel.
            ' This convention matches typical 3D graphics orientation, ensuring all panels have
            ' four adjacencies even for top and bottom faces.

            Select Case panel
                Case PanelType.TopPanel
                    dict("AdjacentAbove") = PanelType.NorthPanel
                    dict("AdjacentBelow") = PanelType.SouthPanel
                    dict("AdjacentLeft") = PanelType.WestPanel
                    dict("AdjacentRight") = PanelType.EastPanel
                Case PanelType.BottomPanel
                    dict("AdjacentAbove") = PanelType.SouthPanel
                    dict("AdjacentBelow") = PanelType.NorthPanel
                    dict("AdjacentLeft") = PanelType.WestPanel
                    dict("AdjacentRight") = PanelType.EastPanel
                Case PanelType.NorthPanel
                    dict("AdjacentAbove") = PanelType.TopPanel
                    dict("AdjacentBelow") = PanelType.BottomPanel
                    dict("AdjacentLeft") = PanelType.WestPanel
                    dict("AdjacentRight") = PanelType.EastPanel
                Case PanelType.SouthPanel
                    dict("AdjacentAbove") = PanelType.TopPanel
                    dict("AdjacentBelow") = PanelType.BottomPanel
                    dict("AdjacentLeft") = PanelType.EastPanel
                    dict("AdjacentRight") = PanelType.WestPanel
                Case PanelType.EastPanel
                    dict("AdjacentAbove") = PanelType.TopPanel
                    dict("AdjacentBelow") = PanelType.BottomPanel
                    dict("AdjacentLeft") = PanelType.NorthPanel
                    dict("AdjacentRight") = PanelType.SouthPanel
                Case PanelType.WestPanel
                    dict("AdjacentAbove") = PanelType.TopPanel
                    dict("AdjacentBelow") = PanelType.BottomPanel
                    dict("AdjacentLeft") = PanelType.SouthPanel
                    dict("AdjacentRight") = PanelType.NorthPanel
            End Select

            ' Add a reference to the grid for this panel to the PanelInfo dictionary
            dict("Grid") = GetPanelGrid(panel)

            PanelInfo(panel) = dict
        Next
    End Sub

    Public Sub PrecomputeAllPanelGrids()
        TopPanelGrid = PrecomputePanelGrid(AddressOf TopPanelRowColToXYZ, Top_a, Top_b, Top_d)
        BottomPanelGrid = PrecomputePanelGrid(AddressOf BottomPanelRowColToXYZ, Bottom_a, Bottom_b, Bottom_d)
        NorthPanelGrid = PrecomputePanelGrid(AddressOf NorthPanelRowColToXYZ, North_d, North_a, North_c)
        SouthPanelGrid = PrecomputePanelGrid(AddressOf SouthPanelRowColToXYZ, South_b, South_c, South_a)
        EastPanelGrid = PrecomputePanelGrid(AddressOf EastPanelRowColToXYZ, East_b, East_c, East_a)
        WestPanelGrid = PrecomputePanelGrid(AddressOf WestPanelRowColToXYZ, West_d, West_a, West_c)
    End Sub

    Private Function PrecomputePanelGrid(rowColToXYZ As Func(Of Integer, Integer, (Integer, Integer, Integer)), origin As (Integer, Integer, Integer), rowEnd As (Integer, Integer, Integer), colEnd As (Integer, Integer, Integer)) As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
        Dim grid As New Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))

        ' Compute number of rows and columns, including both start and end positions
        Dim numRows = Math.Abs(rowEnd.Item1 - origin.Item1) + Math.Abs(rowEnd.Item2 - origin.Item2) + Math.Abs(rowEnd.Item3 - origin.Item3) + 1
        Dim numCols = Math.Abs(colEnd.Item1 - origin.Item1) + Math.Abs(colEnd.Item2 - origin.Item2) + Math.Abs(colEnd.Item3 - origin.Item3) + 1

        For row = 1 To numRows
            For col = 1 To numCols
                grid((row, col)) = rowColToXYZ(row, col)
            Next
        Next
        Return grid
    End Function

    Enum Corner
        a
        b
        c
        d
    End Enum

    ' Calculates all panel corners based on cube center and side length
    Sub populateCorners(center As (Integer, Integer, Integer))
        Const halfSideLength As Integer = 121
        Dim A As (Integer, Integer, Integer) = (center.Item1 - halfSideLength, center.Item2, center.Item3 - halfSideLength)
        Dim B As (Integer, Integer, Integer) = (center.Item1 + halfSideLength, center.Item2, center.Item3 - halfSideLength)
        Dim C As (Integer, Integer, Integer) = (center.Item1 + halfSideLength, center.Item2, center.Item3 + halfSideLength)
        Dim D As (Integer, Integer, Integer) = (center.Item1 - halfSideLength, center.Item2, center.Item3 + halfSideLength)
        Dim bottom As New Dictionary(Of Corner, (Integer, Integer, Integer))
        bottom.Add(Corner.a, A)
        bottom.Add(Corner.b, B)
        bottom.Add(Corner.c, C)
        bottom.Add(Corner.d, D)
        Const elevation As Integer = 162
        Dim Top As New Dictionary(Of Corner, (Integer, Integer, Integer))
        Top.Add(Corner.c, (bottom(Corner.b).Item1, bottom(Corner.b).Item2 + elevation, bottom(Corner.b).Item3))
        Top.Add(Corner.d, (bottom(Corner.a).Item1, bottom(Corner.a).Item2 + elevation, bottom(Corner.a).Item3))
        Top.Add(Corner.b, (bottom(Corner.c).Item1, bottom(Corner.c).Item2 + elevation, bottom(Corner.c).Item3))
        Top.Add(Corner.a, (bottom(Corner.d).Item1, bottom(Corner.d).Item2 + elevation, bottom(Corner.d).Item3))
        Dim North As New Dictionary(Of Corner, (Integer, Integer, Integer))
        North.Add(Corner.c, bottom(Corner.b))
        North.Add(Corner.d, bottom(Corner.a))
        North.Add(Corner.b, (North(Corner.c).Item1, North(Corner.c).Item2 + elevation, North(Corner.c).Item3))
        North.Add(Corner.a, (North(Corner.d).Item1, North(Corner.d).Item2 + elevation, North(Corner.d).Item3))
        Dim South As New Dictionary(Of Corner, (Integer, Integer, Integer))
        South.Add(Corner.c, bottom(Corner.d))
        South.Add(Corner.d, bottom(Corner.c))
        South.Add(Corner.b, (South(Corner.c).Item1, South(Corner.c).Item2 + elevation, South(Corner.c).Item3))
        South.Add(Corner.a, (South(Corner.d).Item1, South(Corner.d).Item2 + elevation, South(Corner.d).Item3))
        Dim West As New Dictionary(Of Corner, (Integer, Integer, Integer))
        West.Add(Corner.c, bottom(Corner.a))
        West.Add(Corner.d, bottom(Corner.d))
        West.Add(Corner.b, (West(Corner.c).Item1, West(Corner.c).Item2 + elevation, West(Corner.c).Item3))
        West.Add(Corner.a, (West(Corner.d).Item1, West(Corner.d).Item2 + elevation, West(Corner.d).Item3))
        Dim East As New Dictionary(Of Corner, (Integer, Integer, Integer))
        East.Add(Corner.c, bottom(Corner.c))
        East.Add(Corner.d, bottom(Corner.b))
        East.Add(Corner.b, (East(Corner.c).Item1, East(Corner.c).Item2 + elevation, East(Corner.c).Item3))
        East.Add(Corner.a, (East(Corner.d).Item1, East(Corner.d).Item2 + elevation, East(Corner.d).Item3))
        Top(Corner.a) = (Top(Corner.a).Item1 + 1, Top(Corner.a).Item2, Top(Corner.a).Item3 - 1)
        Top(Corner.b) = (Top(Corner.b).Item1 - 1, Top(Corner.b).Item2, Top(Corner.b).Item3 - 1)
        Top(Corner.c) = (Top(Corner.c).Item1 - 1, Top(Corner.c).Item2, Top(Corner.c).Item3 + 1)
        Top(Corner.d) = (Top(Corner.d).Item1 + 1, Top(Corner.d).Item2, Top(Corner.d).Item3 + 1)
        bottom(Corner.a) = (bottom(Corner.a).Item1 + 1, bottom(Corner.a).Item2, bottom(Corner.a).Item3 + 1)
        bottom(Corner.b) = (bottom(Corner.b).Item1 - 1, bottom(Corner.b).Item2, bottom(Corner.b).Item3 + 1)
        bottom(Corner.c) = (bottom(Corner.c).Item1 - 1, bottom(Corner.c).Item2, bottom(Corner.c).Item3 - 1)
        bottom(Corner.d) = (bottom(Corner.d).Item1 + 1, bottom(Corner.d).Item2, bottom(Corner.d).Item3 - 1)
        West(Corner.a) = (West(Corner.a).Item1, West(Corner.a).Item2 - 1, West(Corner.a).Item3 - 1)
        West(Corner.b) = (West(Corner.b).Item1, West(Corner.b).Item2 - 1, West(Corner.b).Item3 + 1)
        West(Corner.c) = (West(Corner.c).Item1, West(Corner.c).Item2 + 1, West(Corner.c).Item3 + 1)
        West(Corner.d) = (West(Corner.d).Item1, West(Corner.d).Item2 + 1, West(Corner.d).Item3 - 1)
        North(Corner.a) = (North(Corner.a).Item1 + 1, North(Corner.a).Item2 - 1, North(Corner.a).Item3)
        North(Corner.b) = (North(Corner.b).Item1 - 1, North(Corner.b).Item2 - 1, North(Corner.b).Item3)
        North(Corner.c) = (North(Corner.c).Item1 - 1, North(Corner.c).Item2 + 1, North(Corner.c).Item3)
        North(Corner.d) = (North(Corner.d).Item1 + 1, North(Corner.d).Item2 + 1, North(Corner.d).Item3)
        South(Corner.a) = (South(Corner.a).Item1 - 1, South(Corner.a).Item2 - 1, South(Corner.a).Item3)
        South(Corner.b) = (South(Corner.b).Item1 + 1, South(Corner.b).Item2 - 1, South(Corner.b).Item3)
        South(Corner.c) = (South(Corner.c).Item1 + 1, South(Corner.c).Item2 + 1, South(Corner.c).Item3)
        South(Corner.d) = (South(Corner.d).Item1 - 1, South(Corner.d).Item2 + 1, South(Corner.d).Item3)
        East(Corner.a) = (East(Corner.a).Item1, East(Corner.a).Item2 - 1, East(Corner.a).Item3 + 1)
        East(Corner.b) = (East(Corner.b).Item1, East(Corner.b).Item2 - 1, East(Corner.b).Item3 - 1)
        East(Corner.c) = (East(Corner.c).Item1, East(Corner.c).Item2 + 1, East(Corner.c).Item3 - 1)
        East(Corner.d) = (East(Corner.d).Item1, East(Corner.d).Item2 + 1, East(Corner.d).Item3 + 1)

        Bottom_a = bottom(Corner.a)
        Bottom_b = bottom(Corner.b)
        Bottom_c = bottom(Corner.c)
        Bottom_d = bottom(Corner.d)
        Top_a = Top(Corner.a)
        Top_b = Top(Corner.b)
        Top_c = Top(Corner.c)
        Top_d = Top(Corner.d)
        North_a = North(Corner.a)
        North_b = North(Corner.b)
        North_c = North(Corner.c)
        North_d = North(Corner.d)
        South_a = South(Corner.a)
        South_b = South(Corner.b)
        South_c = South(Corner.c)
        South_d = South(Corner.d)
        West_a = West(Corner.a)
        West_b = West(Corner.b)
        West_c = West(Corner.c)
        West_d = West(Corner.d)
        East_a = East(Corner.a)
        East_b = East(Corner.b)
        East_c = East(Corner.c)
        East_d = East(Corner.d)

        panelsArray = New(PanelType, (Integer, Integer, Integer), (Integer, Integer, Integer))() {
                (PanelType.BottomPanel, Bottom_a, Bottom_c),
                (PanelType.NorthPanel, North_d, North_b),
                (PanelType.EastPanel, East_d, East_b),
                (PanelType.SouthPanel, South_d, South_b),
                (PanelType.WestPanel, West_d, West_b),
                (PanelType.TopPanel, Top_d, Top_b)
            }

        panelNormalsArray = New(PanelType, (Integer, Integer, Integer), (Integer, Integer, Integer))() {
                (PanelType.BottomPanel, CalculateNormal(Bottom_a, Bottom_b, Bottom_c), Bottom_c),
                (PanelType.NorthPanel, CalculateNormal(North_a, North_b, North_c), North_c),
                (PanelType.EastPanel, CalculateNormal(East_a, East_b, East_c), East_c),
                (PanelType.SouthPanel, CalculateNormal(South_a, South_b, South_c), South_c),
                (PanelType.WestPanel, CalculateNormal(West_a, West_b, West_c), West_c),
                (PanelType.TopPanel, CalculateNormal(Top_a, Top_b, Top_c), Top_c)
            }

        panelName_CornerArray = New(PanelCorner, (Integer, Integer, Integer))() {
                (PanelCorner.Bottom_a, Bottom_a),
                (PanelCorner.Bottom_b, Bottom_b),
                (PanelCorner.Bottom_c, Bottom_c),
                (PanelCorner.Bottom_d, Bottom_d),
                (PanelCorner.North_a, North_a),
                (PanelCorner.North_b, North_b),
                (PanelCorner.North_c, North_c),
                (PanelCorner.North_d, North_d),
                (PanelCorner.East_a, East_a),
                (PanelCorner.East_b, East_b),
                (PanelCorner.East_c, East_c),
                (PanelCorner.East_d, East_d),
                (PanelCorner.South_a, South_a),
                (PanelCorner.South_b, South_b),
                (PanelCorner.South_c, South_c),
                (PanelCorner.South_d, South_d),
                (PanelCorner.West_a, West_a),
                (PanelCorner.West_b, West_b),
                (PanelCorner.West_c, West_c),
                (PanelCorner.West_d, West_d),
                (PanelCorner.Top_a, Top_a),
                (PanelCorner.Top_b, Top_b),
                (PanelCorner.Top_c, Top_c),
                (PanelCorner.Top_d, Top_d)
            }
    End Sub

    Function CalculateNormal(firstCorner As (Integer, Integer, Integer), secondCorner As (Integer, Integer, Integer), thirdCorner As (Integer, Integer, Integer)) As (Integer, Integer, Integer)
        Dim edgeVectorFirstToSecond = (secondCorner.Item1 - firstCorner.Item1, secondCorner.Item2 - firstCorner.Item2, secondCorner.Item3 - firstCorner.Item3)
        Dim edgeVectorFirstToThird = (thirdCorner.Item1 - firstCorner.Item1, thirdCorner.Item2 - firstCorner.Item2, thirdCorner.Item3 - firstCorner.Item3)
        Dim crossProduct = (edgeVectorFirstToSecond.Item2 * edgeVectorFirstToThird.Item3 - edgeVectorFirstToSecond.Item3 * edgeVectorFirstToThird.Item2,
                             edgeVectorFirstToSecond.Item3 * edgeVectorFirstToThird.Item1 - edgeVectorFirstToSecond.Item1 * edgeVectorFirstToThird.Item3,
                             edgeVectorFirstToSecond.Item1 * edgeVectorFirstToThird.Item2 - edgeVectorFirstToSecond.Item2 * edgeVectorFirstToThird.Item1)
        Return crossProduct ' Computes the normal vector for a panel from three corners
    End Function

    Public Function TopPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = Top_a ' Returns the (x, y, z) coordinate on the Panel for a given row and column.
        Dim rowEnd = Top_b
        Dim colEnd = Top_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Public Function BottomPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = Bottom_a
        Dim rowEnd = Bottom_b
        Dim colEnd = Bottom_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Public Function NorthPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = North_a
        Dim rowEnd = North_b
        Dim colEnd = North_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Public Function SouthPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = South_a
        Dim rowEnd = South_b
        Dim colEnd = South_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Public Function EastPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = East_a
        Dim rowEnd = East_b
        Dim colEnd = East_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Public Function WestPanelRowColToXYZ(row As Integer, col As Integer) As (Integer, Integer, Integer)
        Dim origin = West_a
        Dim rowEnd = West_b
        Dim colEnd = West_d
        Return PanelRowColToXYZ(origin, rowEnd, colEnd, col, row)
    End Function
    Private Function PanelRowColToXYZ(origin As (Integer, Integer, Integer), rowEnd As (Integer, Integer, Integer), colEnd As (Integer, Integer, Integer), row As Integer, col As Integer) As (Integer, Integer, Integer)

        ' Calculate the step direction for each axis (always integer: -1, 0, or 1)
        Dim rowStep = (Sign(rowEnd.Item1 - origin.Item1), Sign(rowEnd.Item2 - origin.Item2), Sign(rowEnd.Item3 - origin.Item3))
        Dim colStep = (Sign(colEnd.Item1 - origin.Item1), Sign(colEnd.Item2 - origin.Item2), Sign(colEnd.Item3 - origin.Item3))

        Dim x = origin.Item1 + (row - 1) * rowStep.Item1 + (col - 1) * colStep.Item1 ' (row - 1) & (col -1) for 1-based indexing
        Dim y = origin.Item2 + (row - 1) * rowStep.Item2 + (col - 1) * colStep.Item2
        Dim z = origin.Item3 + (row - 1) * rowStep.Item3 + (col - 1) * colStep.Item3

        Return (x, y, z)
    End Function
    Private Function Sign(value As Integer) As Integer
        If value > 0 Then Return 1
        If value < 0 Then Return -1
        Return 0
    End Function
    Private Function GetExtremeIndex(panel As PanelType, itemIndex As Integer, useMin As Boolean) As Integer
        Dim grid = GetPanelGrid(panel)
        If grid.Count = 0 Then Throw New InvalidOperationException("No keys found for the specified panel.")

        Dim extreme As Integer = If(useMin, Integer.MaxValue, Integer.MinValue)
        For Each key In grid.Keys
            Dim value As Integer
            If itemIndex = 1 Then
                value = key.Item1 ' Row
            ElseIf itemIndex = 2 Then
                value = key.Item2 ' Col
            Else
                Throw New ArgumentException("itemIndex must be 1 (row) or 2 (col)")
            End If

            If useMin Then
                If value < extreme Then extreme = value
            Else
                If value > extreme Then extreme = value
            End If
        Next
        Return extreme
    End Function
    Private Function GetPanelGrid(panel As PanelType) As Dictionary(Of (Integer, Integer), (Integer, Integer, Integer))
        Select Case panel
            Case PanelType.TopPanel
                Return TopPanelGrid
            Case PanelType.BottomPanel
                Return BottomPanelGrid
            Case PanelType.NorthPanel
                Return NorthPanelGrid
            Case PanelType.SouthPanel
                Return SouthPanelGrid
            Case PanelType.EastPanel
                Return EastPanelGrid
            Case PanelType.WestPanel
                Return WestPanelGrid
            Case Else
                Throw New ArgumentException("Invalid panel type")
        End Select
    End Function

    Public Function GetFurthestLeftColumnIndex(panel As PanelType) As Integer
        Return GetExtremeIndex(panel, itemIndex:=2, useMin:=True)
    End Function
    Public Function GetFurthestRightColumnIndex(panel As PanelType) As Integer
        Return GetExtremeIndex(panel, itemIndex:=2, useMin:=False)
    End Function
    Public Function GetTopmostRowIndex(panel As PanelType) As Integer
        Return GetExtremeIndex(panel, itemIndex:=1, useMin:=True)
    End Function
    Public Function GetBottommostRowIndex(panel As PanelType) As Integer
        Return GetExtremeIndex(panel, itemIndex:=1, useMin:=False)
    End Function

End Class

#End Region

Public Module ThinningDebugHelpers

    ' Helper method: writes to Console what each parameter "needs/expects"
    ' and what was actually provided.
    Public Sub DumpThinEvenSpatiallyAdaptiveAutoSignatureRequirements(
        ByRef sourceDict As ConcurrentDictionary(Of Integer, MyObject),
        ByRef destDict As ConcurrentDictionary(Of Integer, MyObject),
        numToLeave As Integer,
        observer As (Integer, Integer, Integer),
        keepRadius As Double,
        Optional numBands As Integer = 10,
        Optional closeBiasExponent As Double = 1.5
    )

        Console.WriteLine("===== ThinEvenSpatiallyAdaptiveAuto :: Signature diagnostics =====")
        Console.WriteLine($"Timestamp (UTC): {DateTime.UtcNow:O}")
        Console.WriteLine()

        ' ---- sourceDict ----
        Console.WriteLine("PARAM: sourceDict As ConcurrentDictionary(Of Integer, MyObject) (ByRef)")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - Not Nothing")
        Console.WriteLine("    - Keys are Integer")
        Console.WriteLine("    - Values are not Nothing")
        Console.WriteLine("    - Used for: Keys.ToArray(), Count, indexing: sourceDict(key), TryRemove")
        If sourceDict Is Nothing Then
            Console.WriteLine("  Actual: Nothing")
        Else
            Console.WriteLine($"  Actual: Count={sourceDict.Count}")
            Dim sampleKeys = sourceDict.Keys.Take(5).ToArray()
            Console.WriteLine($"          Sample Keys (up to 5): {(If(sampleKeys.Length = 0, "<none>", String.Join(", ", sampleKeys)))}")

            Dim nullValueCount As Integer = 0
            Dim missingLocationCount As Integer = 0
            Dim sampleLocs As New List(Of String)()

            For Each kvp In sourceDict.Take(25)
                If kvp.Value Is Nothing Then
                    nullValueCount += 1
                Else
                    ' We cannot know the exact type of Location at compile time here beyond what's used:
                    ' obj.Location.X/Y/Z must be readable and convertible to Long via CLng(...)
                    Try
                        Dim x As Long = CLng(kvp.Value.Location.X)
                        Dim y As Long = CLng(kvp.Value.Location.Y)
                        Dim z As Long = CLng(kvp.Value.Location.Z)
                        If sampleLocs.Count < 5 Then sampleLocs.Add($"key={kvp.Key} -> ({x},{y},{z})")
                    Catch
                        missingLocationCount += 1
                    End Try
                End If
            Next

            Console.WriteLine($"          Null values among first 25 entries: {nullValueCount}")
            Console.WriteLine($"          Location/XYZ conversion failures among first 25 entries: {missingLocationCount}")
            If sampleLocs.Count > 0 Then
                Console.WriteLine("          Sample Locations (up to 5):")
                For Each s In sampleLocs
                    Console.WriteLine($"            - {s}")
                Next
            End If
        End If
        Console.WriteLine()

        ' ---- destDict ----
        Console.WriteLine("PARAM: destDict As ConcurrentDictionary(Of Integer, MyObject) (ByRef)")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - Not Nothing (even though this method currently does not add to it)")
        Console.WriteLine("    - Intended as storage for removed objects (comment says so)")
        If destDict Is Nothing Then
            Console.WriteLine("  Actual: Nothing")
        Else
            Console.WriteLine($"  Actual: Count={destDict.Count}")
        End If
        Console.WriteLine()

        ' ---- numToLeave ----
        Console.WriteLine("PARAM: numToLeave As Integer")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - > 0 (method exits early if <= 0)")
        Console.WriteLine("    - < sourceDict.Count to actually thin (method exits early if Count <= numToLeave)")
        Console.WriteLine($"  Actual: {numToLeave}")
        If numToLeave <= 0 Then
            Console.WriteLine("  Note: Method would Exit Sub because numToLeave <= 0.")
        End If
        If sourceDict IsNot Nothing AndAlso sourceDict.Count <= numToLeave Then
            Console.WriteLine("  Note: Method would Exit Sub because sourceDict.Count <= numToLeave.")
        End If
        Console.WriteLine()

        ' ---- observer ----
        Console.WriteLine("PARAM: observer As (Integer, Integer, Integer)")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - 3-tuple of Integers")
        Console.WriteLine("    - Used as a reference point, passed into Distance3D after CLng conversion")
        Console.WriteLine($"  Actual: ({observer.Item1}, {observer.Item2}, {observer.Item3})")
        Console.WriteLine()

        ' ---- keepRadius ----
        Console.WriteLine("PARAM: keepRadius As Double")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - Finite number (not NaN/Infinity)")
        Console.WriteLine("    - Typically >= 0 (negative values make 'd <= keepRadius' unlikely unless d is also negative)")
        Console.WriteLine("    - Used as threshold: if d <= keepRadius => band 0 and always kept")
        Console.WriteLine($"  Actual: {keepRadius}")
        If Double.IsNaN(keepRadius) OrElse Double.IsInfinity(keepRadius) Then
            Console.WriteLine("  Warning: keepRadius is not finite (NaN/Infinity).")
        ElseIf keepRadius < 0 Then
            Console.WriteLine("  Warning: keepRadius < 0; threshold logic may behave unexpectedly.")
        End If
        Console.WriteLine()

        ' ---- numBands ----
        Console.WriteLine("PARAM: numBands As Integer (Optional)")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - >= 2 (because code uses (numBands - 1) as a divisor and indexes bands 0..numBands-1)")
        Console.WriteLine("    - If = 1, (maxDist - keepRadius) / (numBands - 1) divides by zero")
        Console.WriteLine($"  Actual: {numBands}")
        If numBands < 2 Then
            Console.WriteLine("  Warning: numBands < 2 will break band calculation (division by zero / invalid indexing).")
        End If
        Console.WriteLine()

        ' ---- closeBiasExponent ----
        Console.WriteLine("PARAM: closeBiasExponent As Double (Optional)")
        Console.WriteLine("  Expects:")
        Console.WriteLine("    - Finite number (not NaN/Infinity)")
        Console.WriteLine("    - Typical: > 0")
        Console.WriteLine("    - Meaning: exponent > 1 biases keeping closer bands more strongly")
        Console.WriteLine($"  Actual: {closeBiasExponent}")
        If Double.IsNaN(closeBiasExponent) OrElse Double.IsInfinity(closeBiasExponent) Then
            Console.WriteLine("  Warning: closeBiasExponent is not finite (NaN/Infinity).")
        ElseIf closeBiasExponent <= 0 Then
            Console.WriteLine("  Warning: closeBiasExponent <= 0 may invert/flatten weighting behavior.")
        End If
        Console.WriteLine()

        ' ---- Derived expectations (based on how the method uses the signature) ----
        Console.WriteLine("DERIVED EXPECTATIONS (based on method body usage):")
        Console.WriteLine("  - sourceDict.Count and sourceDict.Keys.ToArray() must be safe to call.")
        Console.WriteLine("  - For each key used: sourceDict(key) must succeed during the distance/banding loops.")
        Console.WriteLine("  - Each MyObject should have Location with X/Y/Z readable and convertible via CLng.")
        Console.WriteLine("  - Distance3D must accept the tuple inputs and return a non-negative Double distance.")
        Console.WriteLine("  - When thinning: sourceDict.TryRemove(key, removed) is used; removed may be Nothing if key vanished concurrently.")
        Console.WriteLine("===============================================================")
    End Sub

End Module