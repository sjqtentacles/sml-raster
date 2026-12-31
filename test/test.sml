(* test.sml -- TDD spec for sml-raster.

   Tests use small blank images and assert EXACT pixel values via
   Image.getPixel at known coordinates.  `runAll` holds the original suite;
   the functions after it compare whole framebuffers: against goldens, against
   other primitives that must agree, and against references computed here. *)

structure Tests =
struct
  open Harness

  structure I = Image
  structure R = Raster

  fun b i = Word8.fromInt i

  (* color constructors *)
  fun rgba (r, g, bl, a) : I.rgba8 = { r = b r, g = b g, b = b bl, a = b a }
  val transparent = rgba (0, 0, 0, 0)
  val black  = rgba (0, 0, 0, 255)
  val white  = rgba (255, 255, 255, 255)
  val red    = rgba (255, 0, 0, 255)
  val green  = rgba (0, 255, 0, 255)
  val blue   = rgba (0, 0, 255, 255)

  (* readable pixel comparison (r,g,b,a as ints) *)
  fun pxStr ({ r, g, b = bl, a } : I.rgba8) =
    "(" ^ Int.toString (Word8.toInt r) ^ ","
        ^ Int.toString (Word8.toInt g) ^ ","
        ^ Int.toString (Word8.toInt bl) ^ ","
        ^ Int.toString (Word8.toInt a) ^ ")"

  fun eqPx (p : I.rgba8, q : I.rgba8) =
    #r p = #r q andalso #g p = #g q andalso #b p = #b q andalso #a p = #a q

  fun checkPixel name img (x, y) expected =
    let val actual = I.getPixel img (x, y)
    in if eqPx (expected, actual) then pass name
       else fail name ("at (" ^ Int.toString x ^ "," ^ Int.toString y ^ ") expected "
                       ^ pxStr expected ^ " got " ^ pxStr actual)
    end
  and pass name = check name true
  and fail name detail = check (name ^ " [" ^ detail ^ "]") false

  fun mk (w, h) = R.blank (w, h) transparent

  fun runAll () =
  let
  in
    section "blank";
    let val img = R.blank (8, 8) transparent
    in checkInt "blank width" (8, #width img);
       checkInt "blank height" (8, #height img);
       checkPixel "blank is transparent" img (0,0) transparent;
       checkPixel "blank is transparent (corner)" img (7,7) transparent
    end;

    section "setPixel";
    let val img = R.setPixel (mk (8,8)) (3,4) red
    in checkPixel "setPixel target" img (3,4) red;
       checkPixel "setPixel left neighbor untouched" img (2,4) transparent;
       checkPixel "setPixel right neighbor untouched" img (4,4) transparent;
       checkPixel "setPixel above untouched" img (3,3) transparent;
       checkPixel "setPixel below untouched" img (3,5) transparent
    end;

    section "setPixel clipping";
    let val base = mk (8,8)
        val img = R.setPixel base (~1, 4) red
        val img2 = R.setPixel img (8, 4) green
        val img3 = R.setPixel img2 (4, 99) blue
    in check "setPixel oob does not raise" true;
       checkPixel "setPixel oob no-op left" img3 (0,4) transparent;
       checkPixel "setPixel oob no-op corner" img3 (7,7) transparent
    end;

    section "line horizontal";
    let val img = R.line (mk (8,8)) { x0 = 1, y0 = 2, x1 = 5, y1 = 2 } white
    in checkPixel "hline start" img (1,2) white;
       checkPixel "hline mid"   img (3,2) white;
       checkPixel "hline end"   img (5,2) white;
       checkPixel "hline before start unset" img (0,2) transparent;
       checkPixel "hline after end unset" img (6,2) transparent;
       checkPixel "hline other row unset" img (3,3) transparent
    end;

    section "line vertical";
    let val img = R.line (mk (8,8)) { x0 = 4, y0 = 1, x1 = 4, y1 = 6 } white
    in checkPixel "vline start" img (4,1) white;
       checkPixel "vline mid"   img (4,3) white;
       checkPixel "vline end"   img (4,6) white;
       checkPixel "vline before unset" img (4,0) transparent;
       checkPixel "vline after unset" img (4,7) transparent
    end;

    section "line diagonal";
    let val img = R.line (mk (8,8)) { x0 = 0, y0 = 0, x1 = 4, y1 = 4 } white
    in checkPixel "diag (0,0)" img (0,0) white;
       checkPixel "diag (1,1)" img (1,1) white;
       checkPixel "diag (2,2)" img (2,2) white;
       checkPixel "diag (4,4)" img (4,4) white;
       checkPixel "diag off-line unset" img (0,4) transparent
    end;

    section "fillRect";
    let val img = R.fillRect (mk (8,8)) { x = 2, y = 2, w = 3, h = 2 } green
    in checkPixel "fillRect TL" img (2,2) green;
       checkPixel "fillRect TR" img (4,2) green;
       checkPixel "fillRect BL" img (2,3) green;
       checkPixel "fillRect BR" img (4,3) green;
       checkPixel "fillRect outside left" img (1,2) transparent;
       checkPixel "fillRect outside right" img (5,2) transparent;
       checkPixel "fillRect outside below" img (2,4) transparent
    end;

    section "rect outline";
    let val img = R.rect (mk (8,8)) { x = 1, y = 1, w = 4, h = 4 } blue
    in checkPixel "rect top-left corner" img (1,1) blue;
       checkPixel "rect top-right corner" img (4,1) blue;
       checkPixel "rect bottom-left corner" img (1,4) blue;
       checkPixel "rect bottom-right corner" img (4,4) blue;
       checkPixel "rect top edge" img (2,1) blue;
       checkPixel "rect left edge" img (1,2) blue;
       checkPixel "rect interior unset" img (2,2) transparent;
       checkPixel "rect interior unset 2" img (3,3) transparent
    end;

    section "fillCircle / circle";
    let val img = R.fillCircle (mk (16,16)) { cx = 8, cy = 8, r = 4 } red
    in checkPixel "fillCircle center" img (8,8) red;
       checkPixel "fillCircle near center" img (9,8) red;
       checkPixel "fillCircle inside radius" img (8,11) red;
       checkPixel "fillCircle far corner unset" img (0,0) transparent;
       checkPixel "fillCircle outside radius unset" img (8,14) transparent
    end;
    let val img = R.circle (mk (16,16)) { cx = 8, cy = 8, r = 4 } red
    in checkPixel "circle east point" img (12,8) red;
       checkPixel "circle west point" img (4,8) red;
       checkPixel "circle north point" img (8,4) red;
       checkPixel "circle south point" img (8,12) red;
       checkPixel "circle center unset (outline only)" img (8,8) transparent
    end;

    section "ellipse outline";
    let
      val cx = 12 and cy = 12 and rx = 8 and ry = 5
      val img = R.ellipse (mk (25,25)) { cx = cx, cy = cy, rx = rx, ry = ry } red
      (* symmetry about x = cx and y = cy across the whole framebuffer *)
      fun symmetric () =
        let
          fun loopY y =
            if y >= 25 then true
            else
              let
                fun loopX x =
                  if x >= 25 then true
                  else
                    eqPx (I.getPixel img (x, y), I.getPixel img (2*cx - x, y))
                    andalso eqPx (I.getPixel img (x, y), I.getPixel img (x, 2*cy - y))
                    andalso loopX (x + 1)
              in loopX 0 andalso loopY (y + 1) end
        in loopY 0 end
    in
      checkPixel "ellipse east extreme" img (cx+rx, cy) red;
      checkPixel "ellipse west extreme" img (cx-rx, cy) red;
      checkPixel "ellipse north extreme" img (cx, cy-ry) red;
      checkPixel "ellipse south extreme" img (cx, cy+ry) red;
      checkPixel "ellipse center unset (outline only)" img (cx, cy) transparent;
      checkPixel "ellipse far corner unset" img (0,0) transparent;
      check "ellipse is symmetric about both axes" (symmetric ())
    end;

    section "fillEllipse";
    let
      val cx = 12 and cy = 12 and rx = 8 and ry = 5
      val img = R.fillEllipse (mk (25,25)) { cx = cx, cy = cy, rx = rx, ry = ry } green
    in
      checkPixel "fillEllipse center" img (cx, cy) green;
      checkPixel "fillEllipse interior" img (cx+4, cy+1) green;
      checkPixel "fillEllipse east extreme" img (cx+rx, cy) green;
      checkPixel "fillEllipse north extreme" img (cx, cy-ry) green;
      checkPixel "fillEllipse just past east extreme unset" img (cx+rx+1, cy) transparent;
      checkPixel "fillEllipse far corner unset" img (0,0) transparent
    end;

    section "arc";
    let
      val cx = 12 and cy = 12 and r = 8
      val circ = R.circle (mk (25,25)) { cx = cx, cy = cy, r = r } blue
      val full = R.arc (mk (25,25))
                   { cx = cx, cy = cy, r = r, startAngle = 0.0, endAngle = 2.0 * Math.pi } blue
      val half = R.arc (mk (25,25))
                   { cx = cx, cy = cy, r = r, startAngle = 0.0, endAngle = Math.pi } blue
    in
      check "full-turn arc equals circle primitive" (#data full = #data circ);
      checkPixel "half arc covers +y semicircle" half (cx, cy+r) blue;
      checkPixel "half arc excludes -y semicircle" half (cx, cy-r) transparent;
      checkPixel "half arc start endpoint set" half (cx+r, cy) blue;
      check "arc off-screen center does not raise"
        (let val _ = R.arc (mk (4,4))
                        { cx = ~5, cy = ~5, r = 3, startAngle = 0.0, endAngle = 1.0 } blue
         in true end)
    end;

    section "triangle outline";
    let val img = R.triangle (mk (8,8)) ((0,0),(6,0),(0,6)) white
    in checkPixel "triangle vertex A" img (0,0) white;
       checkPixel "triangle vertex B" img (6,0) white;
       checkPixel "triangle vertex C" img (0,6) white;
       checkPixel "triangle top edge mid" img (3,0) white;
       checkPixel "triangle left edge mid" img (0,3) white;
       checkPixel "triangle interior unset" img (1,1) transparent
    end;

    section "fillTriangle";
    let val img = R.fillTriangle (mk (8,8)) ((1,1),(6,1),(1,6)) green
    in checkPixel "fillTriangle interior" img (2,2) green;
       checkPixel "fillTriangle near right-angle" img (2,3) green;
       checkPixel "fillTriangle vertex" img (1,1) green;
       checkPixel "fillTriangle exterior (above)" img (4,0) transparent;
       checkPixel "fillTriangle exterior (beyond hypotenuse)" img (6,6) transparent
    end;

    section "polyline";
    let val img = R.polyline (mk (8,8)) [(0,0),(0,3),(3,3)] white
    in checkPixel "polyline p0" img (0,0) white;
       checkPixel "polyline corner" img (0,3) white;
       checkPixel "polyline p2" img (3,3) white;
       checkPixel "polyline mid seg1" img (0,1) white;
       checkPixel "polyline mid seg2" img (2,3) white;
       checkPixel "polyline off-path unset" img (3,0) transparent
    end;

    section "fillPolygon";
    let val img = R.fillPolygon (mk (8,8)) [(1,1),(6,1),(6,6),(1,6)] blue
    in checkPixel "fillPolygon interior" img (3,3) blue;
       checkPixel "fillPolygon edge area" img (1,1) blue;
       checkPixel "fillPolygon outside" img (0,0) transparent;
       checkPixel "fillPolygon outside 2" img (7,7) transparent
    end;

    section "blendPixel";
    (* background opaque red, blend half-alpha white over it.
       a = 128. out = (src*128 + dst*(255-128) + 127) div 255
       R: (255*128 + 255*127 + 127) div 255 = (32640+32385+127)/255 = 65152/255 = 255
       G: (255*128 + 0*127 + 127) div 255 = (32640+127)/255 = 32767/255 = 128
       B: same as G = 128
       A: source-over onto an opaque pixel stays opaque: 128 + 127 = 255 *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (1,1) (rgba (255,255,255,128))
    in checkPixel "blendPixel half white over red" img (1,1) (rgba (255,128,128,255));
       checkPixel "blendPixel neighbor unchanged" img (0,1) red
    end;
    (* opaque blend (a=255) overwrites *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (2,2) green
    in checkPixel "blendPixel opaque overwrites" img (2,2) green
    end;
    (* fully transparent blend (a=0) leaves dst *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (2,2) (rgba (0,255,0,0))
    in checkPixel "blendPixel transparent no change" img (2,2) red
    end;

    (* over a transparent destination only the source color counts *)
    let val img = R.blendPixel (mk (2,2)) (0,0) (rgba (255,255,255,128))
    in checkPixel "blendPixel over transparent keeps source" img (0,0) (rgba (255,255,255,128))
    end;
    (* a = 128, da = 128: ao = 128*255 + 128*127 = 48896;
       R: (200*32640 + 100*16256 + 24448) div 48896 = 167; A: 192 *)
    let val bg = R.blank (1,1) (rgba (100,100,100,128))
        val img = R.blendPixel bg (0,0) (rgba (200,200,200,128))
    in checkPixel "blendPixel half over half" img (0,0) (rgba (167,167,167,192))
    end;
    let val bg = R.blank (1,1) (rgba (10,20,30,0))
        val img = R.blendPixel bg (0,0) (rgba (1,2,3,0))
    in checkPixel "blendPixel transparent over transparent no change" img (0,0) (rgba (10,20,30,0))
    end;

    section "blit";
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (2,2), src = src }
    in checkPixel "blit TL" img (2,2) green;
       checkPixel "blit BR" img (4,4) green;
       checkPixel "blit outside before" img (1,2) transparent;
       checkPixel "blit outside after" img (5,5) transparent
    end;
    (* blit clipped at edge *)
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (6,6), src = src }
    in check "blit at edge does not raise" true;
       checkPixel "blit clipped visible" img (6,6) green;
       checkPixel "blit clipped visible corner" img (7,7) green
    end;
    (* blit at negative offset clips *)
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (~1,~1), src = src }
    in check "blit neg offset does not raise" true;
       checkPixel "blit neg offset visible part" img (0,0) green;
       checkPixel "blit neg offset visible part 2" img (1,1) green
    end;

    let
      (* [pixel count, min x, max x, min y, max y] of what was drawn, or [~1] if
         drawing raised *)
      fun extent draw =
        let
          val img : I.image = draw ()
          fun go (i, acc as (n, x0, x1, y0, y1)) =
            if i >= #width img * #height img then [n, x0, x1, y0, y1]
            else
              let val x = i mod #width img and y = i div #width img
              in go (i + 1,
                     if #a (I.getPixel img (x, y)) = 0w0 then acc
                     else (n + 1, Int.min (x0, x), Int.max (x1, x),
                           Int.min (y0, y), Int.max (y1, y)))
              end
        in go (0, (0, 9999, ~1, 9999, ~1)) end
        handle _ => [~1]
      fun same (f : unit -> I.image, g : unit -> I.image) =
        (#data (f ()) = #data (g ())) handle _ => false
      fun covers (f : I.image, g : I.image) =   (* every pixel of g is in f *)
        let fun go i = i < 0 orelse
              ((Word8Vector.sub (#data g, i) = 0w0
                orelse Word8Vector.sub (#data f, i) <> 0w0) andalso go (i - 4))
        in go (Word8Vector.length (#data g) - 1) end
      val none = [0, 9999, ~1, 9999, ~1]
      val maxI = 1073741823 + 1073741824
      val minI = ~maxI - 1
      val m84 = mk (8, 4)
    in
      section "large radii";
      checkIntList "ellipse r=216" ([1220, 34, 466, 34, 466],
        extent (fn () => R.ellipse (mk (500,500)) {cx=250, cy=250, rx=216, ry=216} red));
      checkIntList "fillEllipse r=216" ([147137, 34, 466, 34, 466],
        extent (fn () => R.fillEllipse (mk (500,500)) {cx=250, cy=250, rx=216, ry=216} red));
      checkIntList "ellipse r=1024, partly visible" ([500, 393, 424, 0, 499],
        extent (fn () => R.ellipse (mk (500,500)) {cx= ~600, cy=250, rx=1024, ry=1024} red));
      checkIntList "ellipse r=5000, tip on canvas" ([4, 7, 7, 0, 3],
        extent (fn () => R.ellipse m84 {cx= ~4993, cy=2, rx=5000, ry=5000} red));
      checkIntList "fillEllipse r=5000 covers canvas" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillEllipse m84 {cx=0, cy=0, rx=5000, ry=5000} red));

      section "flat ellipses";
      checkIntList "ellipse 20x1 reaches both tips" ([76, 10, 50, 4, 6],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=20, ry=1} red));
      checkIntList "fillEllipse 20x1 reaches both tips" ([111, 10, 50, 4, 6],
        extent (fn () => R.fillEllipse (mk (60,11)) {cx=30, cy=5, rx=20, ry=1} red));
      checkIntList "ellipse 5x0 is a row" ([11, 25, 35, 5, 5],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=5, ry=0} red));
      checkIntList "ellipse 0x5 is a column" ([11, 30, 30, 0, 10],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=0, ry=5} red));
      check "every ellipse up to 40x40 spans its radii"
        (List.all (fn rx => List.all (fn ry =>
             let val e = {cx=41, cy=41, rx=rx, ry=ry}
                 val out = R.ellipse (mk (83,83)) e red
                 val full = R.fillEllipse (mk (83,83)) e red
             in tl (extent (fn () => out)) = [41-rx, 41+rx, 41-ry, 41+ry]
                andalso tl (extent (fn () => full)) = [41-rx, 41+rx, 41-ry, 41+ry]
                andalso covers (full, out)
             end)
           (List.tabulate (11, fn i => 4 * i))) (List.tabulate (41, fn i => i)));

      section "filled polygons contain their outline";
      checkIntList "square 0..10 is 11x11" ([121, 0, 10, 0, 10],
        extent (fn () => R.fillPolygon (mk (20,20)) [(0,0),(10,0),(10,10),(0,10)] red));
      checkIntList "zero-height polygon is a row" ([9, 1, 9, 3, 3],
        extent (fn () => R.fillPolygon (mk (20,20)) [(1,3),(9,3)] red));
      checkIntList "single point draws nothing" (none,
        extent (fn () => R.fillPolygon (mk (20,20)) [(1,3)] red));
      checkPixel "fillTriangle bottom vertex"
        (R.fillTriangle (mk (8,8)) ((1,1),(6,1),(1,6)) green) (1,6) green;
      checkPixel "even-odd hole stays empty"
        (R.fillPolygon (mk (20,20))
           [(0,0),(12,0),(12,12),(0,12),(0,0),(4,4),(8,4),(8,8),(4,8),(4,4)] red)
        (6,6) transparent;
      let
        val tris = [((1,1),(6,1),(1,6)), ((0,0),(19,7),(5,18)), ((3,19),(11,2),(12,17)),
                    ((~5,4),(25,9),(8,30)), ((2,2),(15,3),(4,3))]
        fun fill t = R.fillTriangle (mk (20,20)) t red
      in
        check "fillTriangle covers triangle"
          (List.all (fn t => covers (fill t, R.triangle (mk (20,20)) t red)) tris);
        check "fillTriangle ignores vertex order"
          (List.all (fn (a, b, c) => same (fn () => fill (a, b, c), fn () => fill (c, b, a))) tris)
      end;
      check "line does not depend on direction"
        (List.all (fn (x, y) =>
             same (fn () => R.line (mk (20,20)) {x0=9, y0=9, x1=x, y1=y} red,
                   fn () => R.line (mk (20,20)) {x0=x, y0=y, x1=9, y1=9} red))
           [(11,10), (7,10), (10,11), (10,5), (0,4), (19,14), (9,0), (0,9), (13,13)]);

      section "clipping of huge shapes";
      (* A clipped line shows the same pixels as the matching part of the whole
         line on a larger canvas. *)
      check "clipped line keeps its pixels"
        (List.all (fn (x0, y0, x1, y1) =>
             let val whole = R.line (mk (60,60)) {x0=x0+20, y0=y0+20, x1=x1+20, y1=y1+20} red
             in same (fn () => R.line (mk (20,20)) {x0=x0, y0=y0, x1=x1, y1=y1} red,
                      fn () => R.blit (mk (20,20)) {dst=(~20,~20), src=whole})
             end)
           [(~20,~7,39,31), (~20,31,39,~7), (~3,~20,14,39), (14,~20,~3,39),
            (~20,5,39,6), (5,39,6,~20), (~20,~20,39,39), (~20,30,5,39)]);
      checkIntList "line across the whole int range" ([4, 0, 3, 0, 3],
        extent (fn () => R.line m84 {x0=minI, y0=minI, x1=maxI, y1=maxI} red));
      checkIntList "polygon edges longer than 46340" ([36, 0, 7, 0, 7],
        extent (fn () => R.fillPolygon (mk (8,8)) [(0,0),(50000,50000),(0,50000)] red));
      checkIntList "polygon over the whole int range" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillPolygon m84 [(minI,minI),(maxI,minI),(maxI,maxI),(minI,maxI)] red));
      checkIntList "rect past maxInt" (none,
        extent (fn () => R.rect m84 {x=maxI, y=maxI, w=maxI, h=maxI} red));
      checkIntList "circle beyond minInt" (none,
        extent (fn () => R.fillCircle m84 {cx=minI, cy=minI, r=3} red));
      checkIntList "blit past maxInt" (none,
        extent (fn () => R.blit m84 {dst=(maxI, minI), src=R.blank (3,3) green}));
      checkIntList "fillCircle covering the canvas" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillCircle m84 {cx=0, cy=0, r=100000} red));
      checkIntList "off-canvas fillEllipse" (none,
        extent (fn () => R.fillEllipse m84 {cx=maxI, cy=0, rx=1000000000, ry=1000000000} red));

      section "inconsistent image records";
      let
        val short = {width=8, height=8, data=Word8Vector.fromList []}
        fun rejects f = (ignore (f () : I.image); false) handle I.Image _ => true | _ => false
      in
        check "short data rejected" (rejects (fn () => R.setPixel short (0,0) red));
        check "short data rejected when nothing is drawn"
          (rejects (fn () => R.setPixel short (99,99) red));
        check "short blit source rejected"
          (rejects (fn () => R.blit m84 {dst=(0,0), src=short}));
        check "huge claimed size rejected"
          (rejects (fn () => R.setPixel {width=maxI, height=maxI, data= #data short} (0,0) red))
      end;

      section "huge fills finish";
      checkIntList "fillRect 10^6 x 10^6" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillRect m84 {x=0, y=0, w=1000000, h=1000000} red));
      checkIntList "fillRect over the whole int range" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillRect m84 {x= ~maxI div 2, y= ~maxI div 2, w=maxI, h=maxI} red))
    end;

    ()
  end

  (* ==================================================================== *)
  (* Whole-image helpers                                                  *)
  (* ==================================================================== *)

  structure C = Raster.Canvas

  val half = rgba (255, 255, 255, 128)
  val grey = rgba (128, 128, 128, 255)

  (* one string per row: '#' where alpha is not 0 *)
  fun grid (img : I.image) =
    List.tabulate (#height img, fn y =>
      CharVector.tabulate (#width img, fn x =>
        if #a (I.getPixel img (x, y)) = 0w0 then #"." else #"#"))

  fun sameImg (a : I.image, b : I.image) =
    #width a = #width b andalso #height a = #height b andalso #data a = #data b

  fun lit (img : I.image) (x, y) = #a (I.getPixel img (x, y)) <> 0w0

  (* does p hold at every pixel position? *)
  fun everywhere (img : I.image) p =
    let
      val w = #width img and h = #height img
      fun go i = i >= w * h orelse (p (i mod w, i div w) andalso go (i + 1))
    in go 0 end

  fun countWhere (img : I.image) p =
    let
      val w = #width img and h = #height img
      fun go (i, n) = if i >= w * h then n
                      else go (i + 1, if p (i mod w, i div w) then n + 1 else n)
    in go (0, 0) end

  fun countLit img = countWhere img (lit img)

  (* every lit pixel of a is lit in b *)
  fun within (a, b) = everywhere a (fn p => not (lit a p) orelse lit b p)

  (* red where p holds, transparent elsewhere *)
  fun mask (w, h) p : I.image =
    { width = w, height = h,
      data = Word8Vector.concat (List.tabulate (w * h, fn i =>
        if p (i mod w, i div w) then Word8Vector.fromList [0w255, 0w0, 0w0, 0w255]
        else Word8Vector.fromList [0w0, 0w0, 0w0, 0w0])) }

  (* sum of the red channel: on black, under white, that is the coverage *)
  fun sumRed (img : I.image) =
    let
      fun go (i, acc) = if i >= Word8Vector.length (#data img) then acc
                        else go (i + 4, acc + Word8.toInt (Word8Vector.sub (#data img, i)))
    in go (0, 0) end
  fun redAt (img : I.image) p = Word8.toInt (#r (I.getPixel img p))

  (* a small generator with the same sequence on every compiler *)
  val seed = ref (0w1 : Word32.word)
  fun reseed n = seed := Word32.fromInt n
  fun rnd n =
    (seed := !seed * 0w1103515245 + 0w12345;
     Word32.toInt (Word32.andb (Word32.>> (!seed, 0w8), 0wxFFFF)) mod n)
  fun noise (w, h) : I.image =
    { width = w, height = h,
      data = Word8Vector.fromList (List.tabulate (4 * w * h, fn _ => Word8.fromInt (rnd 256))) }

  fun raises f = (ignore (f ()); false) handle _ => true
  fun quiet f = (ignore (f ()); true) handle _ => false

  val maxI = 1073741823 + 1073741824
  val minI = ~maxI - 1
  val pi = Math.pi

  fun path rule contours = { rule = rule, antialias = false, contours = contours }
  fun pathAA rule contours = { rule = rule, antialias = true, contours = contours }
  fun pen (width, cap, join) =
    { width = width, cap = cap, join = join, miterLimit = 10.0, closed = false,
      antialias = false }
  fun box (x0, y0, x1, y1) : (real * real) list = [(x0, y0), (x1, y0), (x1, y1), (x0, y1)]
  val star = [(10.0, 1.0), (15.5, 18.0), (1.0, 7.5), (19.0, 7.5), (4.5, 18.0)]

  (* ==================================================================== *)
  (* A catalogue of calls: every shape in its pure and its canvas form     *)
  (* ==================================================================== *)

  (* on a 24 x 20 canvas; several reach past the edges *)
  val modeShapes : (string * (I.image -> I.rgba8 -> I.image)
                           * (R.canvas -> I.rgba8 -> unit)) list =
    let
      val ln = { x0 = ~3, y0 = 2, x1 = 21, y1 = 17 }
      val rc = { x = 3, y = 2, w = 15, h = 11 }
      val rcOff = { x = 14, y = ~4, w = 20, h = 12 }
      val ci = { cx = 11, cy = 9, r = 7 }
      val ciOff = { cx = 2, cy = 17, r = 6 }
      val el = { cx = 12, cy = 10, rx = 10, ry = 5 }
      val ar = { cx = 11, cy = 9, r = 8, startAngle = 0.4, endAngle = 4.2 }
      val tri = ((2, 3), (21, 7), (8, 18))
      val zig = [(1, 1), (9, 15), (9, 15), (17, 2), (1, 1), (22, 19), (30, 4)]
      val bow = [(2, 2), (20, 16), (20, 3), (2, 17)]
      val rr = { x = 2, y = 3, w = 19, h = 13, radius = 5 }
      val ea = { cx = 12, cy = 10, rx = 10, ry = 6, startAngle = 0.5, endAngle = 5.0 }
      val pth = path R.NonZero [star, box (~2.5, 12.25, 9.0, 30.0)]
      val wide = { width = 3.5, cap = R.RoundCap, join = R.RoundJoin, miterLimit = 4.0,
                   closed = false, antialias = false }
      val bend = [(2.0, 16.5), (9.25, 3.0), (14.0, 15.0), (22.0, 4.0), (11.0, 9.0)]
      val tl = { x0 = 3, y0 = 15, x1 = 20, y1 = 4, width = 3 }
      val sp = { width = 3, join = R.MiterJoin }
      val quad = [(4, 4), (18, 3), (20, 15), (6, 16)]
    in
      [ ("line", fn i => R.line i ln, fn c => C.line c ln),
        ("rect", fn i => R.rect i rc, fn c => C.rect c rc),
        ("rect off the edge", fn i => R.rect i rcOff, fn c => C.rect c rcOff),
        ("fillRect", fn i => R.fillRect i rc, fn c => C.fillRect c rc),
        ("fillRect off the edge", fn i => R.fillRect i rcOff, fn c => C.fillRect c rcOff),
        ("circle", fn i => R.circle i ci, fn c => C.circle c ci),
        ("circle off the edge", fn i => R.circle i ciOff, fn c => C.circle c ciOff),
        ("fillCircle", fn i => R.fillCircle i ci, fn c => C.fillCircle c ci),
        ("fillCircle off the edge", fn i => R.fillCircle i ciOff, fn c => C.fillCircle c ciOff),
        ("ellipse", fn i => R.ellipse i el, fn c => C.ellipse c el),
        ("fillEllipse", fn i => R.fillEllipse i el, fn c => C.fillEllipse c el),
        ("arc", fn i => R.arc i ar, fn c => C.arc c ar),
        ("triangle", fn i => R.triangle i tri, fn c => C.triangle c tri),
        ("fillTriangle", fn i => R.fillTriangle i tri, fn c => C.fillTriangle c tri),
        ("polyline", fn i => R.polyline i zig, fn c => C.polyline c zig),
        ("fillPolygon", fn i => R.fillPolygon i bow, fn c => C.fillPolygon c bow),
        ("polygon", fn i => R.polygon i zig, fn c => C.polygon c zig),
        ("roundRect", fn i => R.roundRect i rr, fn c => C.roundRect c rr),
        ("fillRoundRect", fn i => R.fillRoundRect i rr, fn c => C.fillRoundRect c rr),
        ("pieSlice", fn i => R.pieSlice i ar, fn c => C.pieSlice c ar),
        ("chord", fn i => R.chord i ar, fn c => C.chord c ar),
        ("ellipseArc", fn i => R.ellipseArc i ea, fn c => C.ellipseArc c ea),
        ("fillPath", fn i => R.fillPath i pth, fn c => C.fillPath c pth),
        ("strokePolyline", fn i => R.strokePolyline i wide bend,
                           fn c => C.strokePolyline c wide bend),
        ("thickLine", fn i => R.thickLine i tl, fn c => C.thickLine c tl),
        ("strokePolygon", fn i => R.strokePolygon i sp quad,
                          fn c => C.strokePolygon c sp quad) ]
    end

  (* these blend whatever the mode *)
  val blendShapes : (string * (I.image -> I.rgba8 -> I.image)
                            * (R.canvas -> I.rgba8 -> unit)) list =
    let
      val pth = pathAA R.EvenOdd [star, box (~2.5, 12.25, 9.0, 30.0)]
      val wide = { width = 3.5, cap = R.SquareCap, join = R.MiterJoin, miterLimit = 4.0,
                   closed = true, antialias = true }
      val bend = [(2.0, 16.5), (9.25, 3.0), (14.0, 15.0), (30.0, 4.0)]
      val ln = { x0 = ~3, y0 = 2, x1 = 21, y1 = 17 }
      val ci = { cx = 11, cy = 9, r = 7 }
      val el = { cx = 20, cy = 10, rx = 10, ry = 5 }
    in
      [ ("setPixel", fn i => R.setPixel i (7, 6), fn c => C.setPixel c (7, 6)),
        ("blendPixel", fn i => R.blendPixel i (7, 6), fn c => C.blendPixel c (7, 6)),
        ("fillPath, anti-aliased", fn i => R.fillPath i pth, fn c => C.fillPath c pth),
        ("strokePolyline, anti-aliased", fn i => R.strokePolyline i wide bend,
                                         fn c => C.strokePolyline c wide bend),
        ("lineAA", fn i => R.lineAA i ln, fn c => C.lineAA c ln),
        ("circleAA", fn i => R.circleAA i ci, fn c => C.circleAA c ci),
        ("ellipseAA", fn i => R.ellipseAA i el, fn c => C.ellipseAA c el) ]
    end

  (* One random call, as (pure, canvas) forms, for canvases about 40 x 30. *)
  fun randomCall () : (I.image -> I.image) * (R.canvas -> unit) =
    let
      fun co () = rnd 60 - 10
      fun sz () = rnd 25 - 2
      fun an () = real (rnd 1300 - 300) / 100.0
      fun rc () = real (rnd 240 - 40) / 4.0
      val c : I.rgba8 = rgba (rnd 256, rnd 256, rnd 256, if rnd 3 = 0 then 255 else rnd 256)
      fun pts n = List.tabulate (n, fn _ => (co (), co ()))
      fun rpts n = List.tabulate (n, fn _ => (rc (), rc ()))
    in
      case rnd 26 of
        0 => let val p = (co (), co ()) in (fn i => R.setPixel i p c, fn v => C.setPixel v p c) end
      | 1 => let val p = (co (), co ()) in (fn i => R.blendPixel i p c, fn v => C.blendPixel v p c) end
      | 2 => let val a = { x0 = co (), y0 = co (), x1 = co (), y1 = co () }
             in (fn i => R.line i a c, fn v => C.line v a c) end
      | 3 => let val a = { x = co (), y = co (), w = sz (), h = sz () }
             in (fn i => R.rect i a c, fn v => C.rect v a c) end
      | 4 => let val a = { x = co (), y = co (), w = sz (), h = sz () }
             in (fn i => R.fillRect i a c, fn v => C.fillRect v a c) end
      | 5 => let val a = { cx = co (), cy = co (), r = sz () }
             in (fn i => R.circle i a c, fn v => C.circle v a c) end
      | 6 => let val a = { cx = co (), cy = co (), r = sz () }
             in (fn i => R.fillCircle i a c, fn v => C.fillCircle v a c) end
      | 7 => let val a = { cx = co (), cy = co (), rx = sz (), ry = sz () }
             in (fn i => R.ellipse i a c, fn v => C.ellipse v a c) end
      | 8 => let val a = { cx = co (), cy = co (), rx = sz (), ry = sz () }
             in (fn i => R.fillEllipse i a c, fn v => C.fillEllipse v a c) end
      | 9 => let val a = { cx = co (), cy = co (), r = sz (), startAngle = an (), endAngle = an () }
             in (fn i => R.arc i a c, fn v => C.arc v a c) end
      | 10 => let val a = ((co (), co ()), (co (), co ()), (co (), co ()))
              in (fn i => R.triangle i a c, fn v => C.triangle v a c) end
      | 11 => let val a = ((co (), co ()), (co (), co ()), (co (), co ()))
              in (fn i => R.fillTriangle i a c, fn v => C.fillTriangle v a c) end
      | 12 => let val a = pts (rnd 6) in (fn i => R.polyline i a c, fn v => C.polyline v a c) end
      | 13 => let val a = pts (rnd 6) in (fn i => R.fillPolygon i a c, fn v => C.fillPolygon v a c) end
      | 14 => let val a = pts (rnd 6) in (fn i => R.polygon i a c, fn v => C.polygon v a c) end
      | 15 => let val a = { x = co (), y = co (), w = sz (), h = sz (), radius = rnd 9 - 1 }
              in (fn i => R.roundRect i a c, fn v => C.roundRect v a c) end
      | 16 => let val a = { x = co (), y = co (), w = sz (), h = sz (), radius = rnd 9 - 1 }
              in (fn i => R.fillRoundRect i a c, fn v => C.fillRoundRect v a c) end
      | 17 => let val a = { cx = co (), cy = co (), r = sz (), startAngle = an (), endAngle = an () }
              in (fn i => R.pieSlice i a c, fn v => C.pieSlice v a c) end
      | 18 => let val a = { cx = co (), cy = co (), r = sz (), startAngle = an (), endAngle = an () }
              in (fn i => R.chord i a c, fn v => C.chord v a c) end
      | 19 => let val a = { cx = co (), cy = co (), rx = sz (), ry = sz (),
                            startAngle = an (), endAngle = an () }
              in (fn i => R.ellipseArc i a c, fn v => C.ellipseArc v a c) end
      | 20 => let val a = { rule = if rnd 2 = 0 then R.EvenOdd else R.NonZero,
                            antialias = rnd 2 = 0,
                            contours = List.tabulate (rnd 3, fn _ => rpts (rnd 6)) }
              in (fn i => R.fillPath i a c, fn v => C.fillPath v a c) end
      | 21 => let val a = { width = real (rnd 40) / 4.0,
                            cap = (case rnd 3 of 0 => R.ButtCap | 1 => R.RoundCap | _ => R.SquareCap),
                            join = (case rnd 3 of 0 => R.MiterJoin | 1 => R.RoundJoin | _ => R.BevelJoin),
                            miterLimit = real (rnd 12), closed = rnd 2 = 0, antialias = rnd 2 = 0 }
                  val p = rpts (rnd 5)
              in (fn i => R.strokePolyline i a p c, fn v => C.strokePolyline v a p c) end
      | 22 => let val a = { x0 = co (), y0 = co (), x1 = co (), y1 = co (), width = rnd 7 - 1 }
              in (fn i => R.thickLine i a c, fn v => C.thickLine v a c) end
      | 23 => let val a = { x0 = co (), y0 = co (), x1 = co (), y1 = co () }
              in (fn i => R.lineAA i a c, fn v => C.lineAA v a c) end
      | 24 => let val a = { cx = co (), cy = co (), rx = sz (), ry = sz () }
              in (fn i => R.ellipseAA i a c, fn v => C.ellipseAA v a c) end
      | _ => let val a = { dst = (co (), co ()), src = noise (rnd 9, rnd 9) }
             in if rnd 2 = 0 then (fn i => R.blit i a, fn v => C.blit v a)
                else (fn i => R.blitOver i a, fn v => C.blitOver v a)
             end
    end

  (* ==================================================================== *)
  (* Golden framebuffers for the original fifteen drawing functions.       *)
  (* They pin the pixels these functions have always drawn.                *)
  (* ==================================================================== *)

  fun goldenTests () =
    let
      val scenes : (string * (unit -> I.image)) list =
        [ ("setPixel", fn () => R.setPixel (mk (5,3)) (3,1) red),
          ("line, eight octants", fn () =>
             foldl (fn ((x, y), img) => R.line img {x0=6, y0=6, x1=x, y1=y} red) (mk (13,13))
               [(12,8), (8,12), (4,12), (0,8), (0,4), (4,0), (8,0), (12,4)]),
          ("line, both ends off canvas", fn () =>
             R.line (mk (12,8)) {x0= ~5, y0=1, x1=20, y1=9} red),
          ("line, one end off canvas", fn () =>
             R.line (mk (12,8)) {x0=3, y0=6, x1=30, y1= ~9} red),
          ("rect", fn () => R.rect (mk (10,7)) {x=1, y=1, w=8, h=5} red),
          ("rect, partly off canvas", fn () => R.rect (mk (8,6)) {x= ~3, y=2, w=7, h=9} red),
          ("fillRect, partly off canvas", fn () =>
             R.fillRect (mk (8,6)) {x= ~2, y=3, w=6, h=10} red),
          ("circle", fn () => R.circle (mk (13,13)) {cx=6, cy=6, r=5} red),
          ("circle, partly off canvas", fn () => R.circle (mk (10,8)) {cx=1, cy=2, r=6} red),
          ("fillCircle", fn () => R.fillCircle (mk (13,13)) {cx=6, cy=6, r=5} red),
          ("fillCircle, partly off canvas", fn () =>
             R.fillCircle (mk (10,8)) {cx=9, cy=7, r=4} red),
          ("ellipse", fn () => R.ellipse (mk (17,9)) {cx=8, cy=4, rx=7, ry=3} red),
          ("ellipse, partly off canvas", fn () =>
             R.ellipse (mk (10,8)) {cx=0, cy=7, rx=8, ry=5} red),
          ("fillEllipse", fn () => R.fillEllipse (mk (17,9)) {cx=8, cy=4, rx=7, ry=3} red),
          ("fillEllipse, tall", fn () => R.fillEllipse (mk (9,13)) {cx=4, cy=6, rx=2, ry=6} red),
          ("arc, first quarter turn", fn () =>
             R.arc (mk (15,15)) {cx=7, cy=7, r=6, startAngle=0.1, endAngle=1.4} red),
          ("arc, three quarter turns", fn () =>
             R.arc (mk (15,15)) {cx=7, cy=7, r=6, startAngle=1.7, endAngle=6.1} red),
          ("triangle", fn () => R.triangle (mk (12,10)) ((1,1), (10,3), (4,8)) red),
          ("fillTriangle", fn () => R.fillTriangle (mk (12,10)) ((1,1), (10,3), (4,8)) red),
          ("fillTriangle, partly off canvas", fn () =>
             R.fillTriangle (mk (10,8)) ((~4,2), (7,~3), (12,11)) red),
          ("polyline", fn () => R.polyline (mk (12,8)) [(0,7), (3,0), (6,7), (9,0), (11,4)] red),
          ("fillPolygon, concave", fn () =>
             R.fillPolygon (mk (13,11)) [(1,1), (11,1), (11,9), (6,4), (1,9)] red),
          ("fillPolygon, self-crossing", fn () =>
             R.fillPolygon (mk (13,11)) [(1,1), (11,9), (11,1), (1,9)] red),
          ("blit, partly off canvas", fn () =>
             R.blit (mk (8,6)) {dst=(5,~2), src=R.circle (mk (7,7)) {cx=3, cy=3, r=3} red}) ]
      val goldens =
       [
        ("setPixel",
         [".....",
          "...#.",
          "....."]),
        ("line, eight octants",
         ["....#...#....",
          "....#...#....",
          ".....#.#.....",
          ".....#.#.....",
          "##...#.#...##",
          "..###.#.###..",
          ".....###.....",
          "..###.#.###..",
          "##...#.#...##",
          ".....#.#.....",
          ".....#.#.....",
          "....#...#....",
          "....#...#...."]),
        ("line, both ends off canvas",
         ["............",
          "............",
          "............",
          "###.........",
          "...###......",
          "......####..",
          "..........##",
          "............"]),
        ("line, one end off canvas",
         ["............",
          "............",
          "..........##",
          "........##..",
          "......##....",
          "....##......",
          "...#........",
          "............"]),
        ("rect",
         ["..........",
          ".########.",
          ".#......#.",
          ".#......#.",
          ".#......#.",
          ".########.",
          ".........."]),
        ("rect, partly off canvas",
         ["........",
          "........",
          "####....",
          "...#....",
          "...#....",
          "...#...."]),
        ("fillRect, partly off canvas",
         ["........",
          "........",
          "........",
          "####....",
          "####....",
          "####...."]),
        ("circle",
         [".............",
          "....#####....",
          "...#.....#...",
          "..#.......#..",
          ".#.........#.",
          ".#.........#.",
          ".#.........#.",
          ".#.........#.",
          ".#.........#.",
          "..#.......#..",
          "...#.....#...",
          "....#####....",
          "............."]),
        ("circle, partly off canvas",
         [".......#..",
          ".......#..",
          ".......#..",
          ".......#..",
          ".......#..",
          "......#...",
          ".....#....",
          "....#....."]),
        ("fillCircle",
         [".............",
          "....#####....",
          "...#######...",
          "..#########..",
          ".###########.",
          ".###########.",
          ".###########.",
          ".###########.",
          ".###########.",
          "..#########..",
          "...#######...",
          "....#####....",
          "............."]),
        ("fillCircle, partly off canvas",
         ["..........",
          "..........",
          "..........",
          "........##",
          "......####",
          "......####",
          ".....#####",
          ".....#####"]),
        ("ellipse",
         [".................",
          ".....#######.....",
          "..###.......###..",
          ".#.............#.",
          ".#.............#.",
          ".#.............#.",
          "..###.......###..",
          ".....#######.....",
          "................."]),
        ("ellipse, partly off canvas",
         ["..........",
          "..........",
          "####......",
          "....##....",
          "......#...",
          ".......#..",
          "........#.",
          "........#."]),
        ("fillEllipse",
         [".................",
          ".....#######.....",
          "..#############..",
          ".###############.",
          ".###############.",
          ".###############.",
          "..#############..",
          ".....#######.....",
          "................."]),
        ("fillEllipse, tall",
         ["....#....",
          "...###...",
          "...###...",
          "..#####..",
          "..#####..",
          "..#####..",
          "..#####..",
          "..#####..",
          "..#####..",
          "..#####..",
          "...###...",
          "...###...",
          "....#...."]),
        ("arc, first quarter turn",
         ["...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          ".............#.",
          ".............#.",
          "............#..",
          "...........#...",
          "..........#....",
          ".........#.....",
          "..............."]),
        ("arc, three quarter turns",
         ["...............",
          ".....#####.....",
          "....#.....#....",
          "...#.......#...",
          "..#.........#..",
          ".#...........#.",
          ".#.............",
          ".#.............",
          ".#.............",
          ".#.............",
          "..#............",
          "...#...........",
          "....#..........",
          ".....##........",
          "..............."]),
        ("triangle",
         ["............",
          ".###........",
          ".#..####....",
          "..#.....###.",
          "..#......#..",
          "...#....#...",
          "...#..##....",
          "....##......",
          "....#.......",
          "............"]),
        ("fillTriangle",
         ["............",
          ".###........",
          ".#######....",
          "..#########.",
          "..########..",
          "...######...",
          "...#####....",
          "....##......",
          "....#.......",
          "............"]),
        ("fillTriangle, partly off canvas",
         ["#########.",
          "#########.",
          "##########",
          "##########",
          "##########",
          ".#########",
          "...#######",
          ".....#####"]),
        ("polyline",
         ["...#.....#..",
          "...#.....#..",
          "..#.#...#.#.",
          "..#.#...#.#.",
          ".#...#.#...#",
          ".#...#.#....",
          "#.....#.....",
          "#.....#....."]),
        ("fillPolygon, concave",
         [".............",
          ".###########.",
          ".###########.",
          ".###########.",
          ".###########.",
          ".#####.#####.",
          ".####...####.",
          ".###.....###.",
          ".##.......##.",
          ".#.........#.",
          "............."]),
        ("fillPolygon, self-crossing",
         [".............",
          ".#.........#.",
          ".##.......##.",
          ".####...####.",
          ".#####.#####.",
          ".###########.",
          ".#####.#####.",
          ".####...####.",
          ".##.......##.",
          ".#.........#.",
          "............."]),
        ("blit, partly off canvas",
         [".....#..",
          ".....#..",
          ".....#..",
          "......#.",
          ".......#",
          "........"])
       ]
    in
      section "golden framebuffers";
      checkInt "one golden per scene" (length scenes, length goldens);
      ListPair.app
        (fn ((name, draw), (name', expected)) =>
           (checkString ("golden name: " ^ name) (name', name);
            checkStringList ("golden: " ^ name) (expected, grid (draw ()))))
        (scenes, goldens)
    end

  (* ==================================================================== *)
  (* Row 8: oracles and degenerate inputs for the original functions       *)
  (* ==================================================================== *)

  fun baselineTests () =
    let
      val base = mk (20, 20)
      val empty = grid base
      fun nothing name img = checkStringList name (empty, grid img)
    in
      section "degenerate inputs draw nothing";
      nothing "rect w = 0" (R.rect base { x = 3, y = 3, w = 0, h = 5 } red);
      nothing "rect h < 0" (R.rect base { x = 3, y = 3, w = 5, h = ~2 } red);
      nothing "fillRect w = 0" (R.fillRect base { x = 3, y = 3, w = 0, h = 5 } red);
      nothing "fillRect h < 0" (R.fillRect base { x = 3, y = 3, w = 5, h = ~2 } red);
      nothing "circle r < 0" (R.circle base { cx = 9, cy = 9, r = ~1 } red);
      nothing "fillCircle r < 0" (R.fillCircle base { cx = 9, cy = 9, r = ~1 } red);
      nothing "ellipse rx < 0" (R.ellipse base { cx = 9, cy = 9, rx = ~1, ry = 4 } red);
      nothing "fillEllipse ry < 0" (R.fillEllipse base { cx = 9, cy = 9, rx = 4, ry = ~1 } red);
      nothing "arc r < 0" (R.arc base { cx = 9, cy = 9, r = ~1, startAngle = 0.0, endAngle = 7.0 } red);
      nothing "polyline []" (R.polyline base [] red);
      nothing "fillPolygon []" (R.fillPolygon base [] red);
      nothing "blit of an empty image" (R.blit base { dst = (3, 3), src = mk (0, 0) });

      section "degenerate inputs draw one pixel or one line";
      checkIntList "rect 1x1" ([1], [countLit (R.rect base { x = 4, y = 5, w = 1, h = 1 } red)]);
      checkPixel "rect 1x1 pixel" (R.rect base { x = 4, y = 5, w = 1, h = 1 } red) (4, 5) red;
      checkInt "circle r = 0" (1, countLit (R.circle base { cx = 9, cy = 9, r = 0 } red));
      checkInt "fillCircle r = 0" (1, countLit (R.fillCircle base { cx = 9, cy = 9, r = 0 } red));
      checkInt "ellipse 0x0" (1, countLit (R.ellipse base { cx = 9, cy = 9, rx = 0, ry = 0 } red));
      checkInt "line of one point" (1, countLit (R.line base { x0 = 3, y0 = 4, x1 = 3, y1 = 4 } red));
      checkInt "polyline of one point" (1, countLit (R.polyline base [(3, 4)] red));
      check "polyline of two points is line"
        (sameImg (R.polyline base [(3, 4), (15, 9)] red,
                  R.line base { x0 = 3, y0 = 4, x1 = 15, y1 = 9 } red));
      check "fillPolygon of two points is line"
        (sameImg (R.fillPolygon base [(3, 4), (15, 9)] red,
                  R.line base { x0 = 3, y0 = 4, x1 = 15, y1 = 9 } red));
      check "fillTriangle of one repeated point is that pixel"
        (sameImg (R.fillTriangle base ((6, 6), (6, 6), (6, 6)) red, R.setPixel base (6, 6) red));
      check "rect 5x1 is a row"
        (sameImg (R.rect base { x = 2, y = 3, w = 5, h = 1 } red,
                  R.line base { x0 = 2, y0 = 3, x1 = 6, y1 = 3 } red));

      section "clipping (pixel checks)";
      nothing "setPixel left of the image" (R.setPixel base (~1, 4) red);
      nothing "setPixel right of the image" (R.setPixel base (20, 4) red);
      nothing "setPixel below the image" (R.setPixel base (4, 99) red);
      nothing "blendPixel outside the image" (R.blendPixel base (4, ~1) red);
      checkInt "blit at the edge keeps 2x2 of 3x3"
        (4, countLit (R.blit base { dst = (18, 18), src = R.blank (3, 3) green }));
      checkInt "blit at a negative offset keeps 2x2 of 3x3"
        (4, countLit (R.blit base { dst = (~1, ~1), src = R.blank (3, 3) green }));
      nothing "blit wholly outside" (R.blit base { dst = (20, 0), src = R.blank (3, 3) green });
      checkInt "line from far outside ends on the canvas"
        (20, countLit (R.line base { x0 = ~1073741824, y0 = 7, x1 = 1073741824, y1 = 7 } red));

      section "circle and ellipse agree";
      check "circle r = ellipse r,r for r = 0..39"
        (List.all (fn r =>
             sameImg (R.circle (mk (83, 83)) { cx = 41, cy = 41, r = r } red,
                      R.ellipse (mk (83, 83)) { cx = 41, cy = 41, rx = r, ry = r } red))
           (List.tabulate (40, fn r => r)));
      check "fillCircle r = fillEllipse r,r for r = 0..39"
        (List.all (fn r =>
             sameImg (R.fillCircle (mk (83, 83)) { cx = 41, cy = 41, r = r } red,
                      R.fillEllipse (mk (83, 83)) { cx = 41, cy = 41, rx = r, ry = r } red))
           (List.tabulate (40, fn r => r)));
      check "fillCircle contains circle for r = 0..39"
        (List.all (fn r =>
             within (R.circle (mk (83, 83)) { cx = 41, cy = 41, r = r } red,
                     R.fillCircle (mk (83, 83)) { cx = 41, cy = 41, r = r } red))
           (List.tabulate (40, fn r => r)));
      check "circle has eightfold symmetry"
        (let val img = R.circle (mk (41, 41)) { cx = 20, cy = 20, r = 17 } red
         in everywhere img (fn (x, y) =>
              lit img (x, y) = lit img (y, x) andalso lit img (x, y) = lit img (40 - x, y)
              andalso lit img (x, y) = lit img (x, 40 - y))
         end);

      section "rectangles agree";
      check "fillRect is fillPolygon of its corners"
        (List.all (fn (x, y, w, h) =>
             sameImg (R.fillRect base { x = x, y = y, w = w, h = h } red,
                      R.fillPolygon base [(x, y), (x + w - 1, y), (x + w - 1, y + h - 1),
                                          (x, y + h - 1)] red))
           [(2, 3, 9, 6), (0, 0, 20, 20), (~5, ~5, 12, 9), (15, 12, 30, 30), (7, 7, 1, 1),
            (4, 9, 13, 1)]);
      check "fillRect contains rect"
        (within (R.rect base { x = 2, y = 3, w = 9, h = 6 } red,
                 R.fillRect base { x = 2, y = 3, w = 9, h = 6 } red));
      check "rect is fillRect less its inside"
        (sameImg (R.rect base { x = 2, y = 3, w = 9, h = 6 } red,
                  R.fillRect (R.fillRect base { x = 2, y = 3, w = 9, h = 6 } red)
                    { x = 3, y = 4, w = 7, h = 4 } transparent));
      check "fillRect counts w * h pixels"
        (countLit (R.fillRect base { x = 2, y = 3, w = 9, h = 6 } red) = 54);

      section "fillPolygon against a point-in-polygon reference";
      (* A pixel is filled exactly when it is on the outline or the even-odd
         crossing count of a ray to its right is odd. *)
      let
        fun insideEvenOdd pts (px, py) =
          let
            val edges = ListPair.zip (pts, tl pts @ [hd pts])
            fun crosses ((x0, y0), (x1, y1)) =
              let val (xa, ya, xb, yb) = if y0 < y1 then (x0, y0, x1, y1) else (x1, y1, x0, y0)
              in ya <= py andalso py < yb
                 andalso (px - xa) * (yb - ya) < (xb - xa) * (py - ya)
              end
          in length (List.filter crosses edges) mod 2 = 1 end
        fun agrees pts =
          let
            val fill = R.fillPolygon (mk (24, 24)) pts red
            val outline = R.polygon (mk (24, 24)) pts red
          in everywhere fill (fn p => lit fill p = (lit outline p orelse insideEvenOdd pts p)) end
      in
        check "convex" (agrees [(3, 2), (20, 6), (16, 21), (5, 17)]);
        check "concave" (agrees [(1, 1), (22, 1), (22, 22), (12, 8), (1, 22)]);
        check "self-crossing" (agrees [(1, 1), (22, 20), (22, 2), (2, 21)]);
        check "star" (agrees [(12, 0), (18, 23), (0, 8), (23, 8), (5, 23)]);
        check "partly off canvas" (agrees [(~6, 4), (30, ~3), (17, 29), (3, 12)]);
        check "thin sliver" (agrees [(0, 0), (23, 1), (23, 2)])
      end;

      section "outlines lie inside their fills";
      check "polyline closed is inside fillPolygon"
        (List.all (fn pts =>
             within (R.polyline (mk (24, 24)) (pts @ [hd pts]) red,
                     R.fillPolygon (mk (24, 24)) pts red))
           [[(3, 2), (20, 6), (16, 21), (5, 17)], [(1, 1), (22, 20), (22, 2), (2, 21)],
            [(12, 0), (18, 23), (0, 8), (23, 8), (5, 23)]]);

      section "inputs are not changed";
      let
        val () = reseed 11
        val img = noise (24, 20)
        val copy = Word8Vector.fromList (Word8Vector.foldr (op ::) [] (#data img))
        val results = map (fn (_, pure, _) => pure img half) (modeShapes @ blendShapes)
      in
        check "every pure function leaves its input as it was" (#data img = copy);
        check "and returns an image of the same size"
          (List.all (fn (r : I.image) => #width r = 24 andalso #height r = 20) results)
      end;

      section "blendPixel";
      checkPixel "half white over half black"
        (R.blendPixel (R.blank (1, 1) (rgba (0, 0, 0, 128))) (0, 0) half) (0, 0)
        (rgba (170, 170, 170, 192));
      checkPixel "alpha 1 over transparent keeps the color"
        (R.blendPixel (mk (1, 1)) (0, 0) (rgba (9, 8, 7, 1))) (0, 0) (rgba (9, 8, 7, 1));
      checkPixel "alpha 1 over opaque moves a channel by at most one"
        (R.blendPixel (R.blank (1, 1) black) (0, 0) (rgba (255, 127, 0, 1))) (0, 0)
        (rgba (1, 0, 0, 255));
      checkPixel "alpha 254 over opaque"
        (R.blendPixel (R.blank (1, 1) white) (0, 0) (rgba (0, 0, 0, 254))) (0, 0)
        (rgba (1, 1, 1, 255))
    end

  (* ==================================================================== *)
  (* Row 14: arc angles                                                    *)
  (* ==================================================================== *)

  fun arcTests () =
    let
      val cx = 12 and cy = 12 and r = 8
      fun arc (s, e) = R.arc (mk (25, 25)) { cx = cx, cy = cy, r = r, startAngle = s, endAngle = e } red
      val q1 = arc (0.01, pi / 2.0 - 0.01)
      val q2 = arc (pi / 2.0 + 0.01, pi - 0.01)
      val q3 = arc (pi + 0.01, 1.5 * pi - 0.01)
      val q4 = arc (1.5 * pi + 0.01, 2.0 * pi - 0.01)
      (* (5, 6) is on the midpoint circle of radius 8 *)
      val se = (cx + 5, cy + 6) and sw = (cx - 5, cy + 6)
      val nw = (cx - 5, cy - 6) and ne = (cx + 5, cy - 6)
      fun only name img p =
        check name (List.all (fn q => lit img q = (q = p)) [se, sw, nw, ne])
    in
      section "arc angles run clockwise on screen";
      only "0 .. pi/2 is the lower right quarter" q1 se;
      only "pi/2 .. pi is the lower left quarter" q2 sw;
      only "pi .. 3pi/2 is the upper left quarter" q3 nw;
      only "3pi/2 .. 2pi is the upper right quarter" q4 ne;
      checkPixel "pi/2 is the bottom of the circle" (arc (pi / 2.0 - 0.05, pi / 2.0 + 0.05))
        (cx, cy + r) red;
      checkPixel "pi is the left of the circle" (arc (pi - 0.05, pi + 0.05)) (cx - r, cy) red;
      checkPixel "3pi/2 is the top of the circle" (arc (1.5 * pi - 0.05, 1.5 * pi + 0.05))
        (cx, cy - r) red;
      check "the four quarters with a little overlap make the circle"
        (sameImg (foldl (fn ((s, e), img) =>
                           R.arc img { cx = cx, cy = cy, r = r, startAngle = s, endAngle = e } red)
                    (mk (25, 25))
                    [(~0.1, pi / 2.0 + 0.1), (pi / 2.0 - 0.1, pi + 0.1),
                     (pi - 0.1, 1.5 * pi + 0.1), (1.5 * pi - 0.1, 2.0 * pi + 0.1)],
                  R.circle (mk (25, 25)) { cx = cx, cy = cy, r = r } red));
      check "the quarters do not overlap" (countLit q1 + countLit q2 + countLit q3 + countLit q4
                                           < countLit (arc (0.0, 7.0)));
      check "a negative start: -pi/2 .. 0 is 3pi/2 .. 2pi"
        (sameImg (arc (~ pi / 2.0 + 0.01, ~0.01), q4));
      check "a start beyond one turn: 2pi .. 5pi/2 is 0 .. pi/2"
        (sameImg (arc (2.0 * pi + 0.01, 2.5 * pi - 0.01), q1));
      checkInt "end before start draws nothing" (0, countLit (arc (1.5 * pi, 0.5 * pi)));
      checkInt "an empty sweep off any pixel draws nothing" (0, countLit (arc (0.3, 0.3)));
      let val right = arc (1.5 * pi + 0.01, 2.5 * pi - 0.01)
      in
        checkPixel "3pi/2 .. 5pi/2 crosses 0: east point" right (cx + r, cy) red;
        checkPixel "3pi/2 .. 5pi/2 crosses 0: west point unset" right (cx - r, cy) transparent;
        check "3pi/2 .. 5pi/2 is the right half"
          (everywhere right (fn (x, y) => not (lit right (x, y)) orelse x > cx))
      end;
      check "more than one turn is the circle"
        (sameImg (arc (~3.0, 9.0), R.circle (mk (25, 25)) { cx = cx, cy = cy, r = r } red));
      checkInt "NaN angles draw nothing" (0, countLit (arc (0.0, 0.0 / 0.0)))
    end

  (* ==================================================================== *)
  (* Row 6: the canvas                                                     *)
  (* ==================================================================== *)

  fun canvasTests () =
    let
      val () = reseed 6
      val base = noise (24, 20)
    in
      section "canvas basics";
      checkEq "size" ((7, 3), let val r = ref (0, 0)
                              in ignore (R.withCanvas (mk (7, 3)) (fn c => r := C.size c)); !r end);
      check "withCanvas with nothing drawn returns an equal image"
        (sameImg (base, R.withCanvas base (fn _ => ())));
      let
        val seen = ref []
        val out = R.withCanvas (mk (4, 4)) (fn c =>
          (C.setPixel c (1, 2) red;
           seen := [C.getPixel c (1, 2), C.getPixel c (0, 0), C.getPixel c (~1, 0),
                    C.getPixel c (4, 0), C.getPixel c (0, 4), C.getPixel c (0, ~1)]))
      in
        check "getPixel reads what was drawn, NONE outside"
          (case !seen of
             [SOME a, SOME b, NONE, NONE, NONE, NONE] => eqPx (a, red) andalso eqPx (b, transparent)
           | _ => false);
        checkPixel "and the result has it" out (1, 2) red
      end;
      let
        val snap = ref (mk (0, 0))
        val out = R.withCanvas (mk (4, 4)) (fn c =>
          (C.setPixel c (0, 0) red; snap := C.toImage c; C.setPixel c (1, 1) green))
      in
        check "toImage is a snapshot" (lit (!snap) (0, 0) andalso not (lit (!snap) (1, 1)));
        check "later drawing reaches the result only" (lit out (1, 1))
      end;
      let
        val kept = ref NONE
        val out = R.withCanvas (mk (4, 4)) (fn c => (kept := SOME c; C.setPixel c (0, 0) red))
        val pixelsBefore = grid out
      in
        (case !kept of SOME c => C.fillRect c { x = 0, y = 0, w = 4, h = 4 } green | NONE => ());
        checkStringList "drawing on a kept canvas does not reach the image" (pixelsBefore, grid out)
      end;
      check "an exception from the function passes through"
        ((ignore (R.withCanvas base (fn _ => raise Fail "stop")); false)
         handle Fail "stop" => true | _ => false);
      check "an inconsistent image is rejected"
        ((ignore (R.withCanvas { width = 2, height = 2, data = Word8Vector.fromList [0w0] }
                    (fn _ => ())); false)
         handle I.Image _ => true | _ => false);
      check "a 0 x 0 image can be drawn on"
        (quiet (fn () => R.withCanvas (mk (0, 0)) (fn c =>
           (C.setMode c R.Over; C.fillRect c { x = ~5, y = ~5, w = 10, h = 10 } red;
            C.circleAA c { cx = 0, cy = 0, r = 3 } red;
            C.fillPath c (pathAA R.NonZero [box (~1.0, ~1.0, 1.0, 1.0)]) red))));

      section "each canvas primitive equals its pure counterpart";
      app (fn (name, pure, canvas) =>
             check name
               (List.all (fn color => sameImg (pure base color,
                                               R.withCanvas base (fn c => canvas c color)))
                  [red, half, rgba (10, 200, 30, 77), transparent]))
          (modeShapes @ blendShapes);
      let
        val src = noise (9, 7)
        val a = { dst = (20, ~3), src = src }
        val b = { dst = (3, 4), src = src, srcRect = { x = 2, y = 1, w = 5, h = 9 } }
      in
        check "blit" (sameImg (R.blit base a, R.withCanvas base (fn c => C.blit c a)));
        check "blitOver" (sameImg (R.blitOver base a, R.withCanvas base (fn c => C.blitOver c a)));
        check "blitRegion"
          (sameImg (R.blitRegion base b, R.withCanvas base (fn c => C.blitRegion c b)));
        check "blitRegionOver"
          (sameImg (R.blitRegionOver base b, R.withCanvas base (fn c => C.blitRegionOver c b)))
      end;

      section "a batch on one canvas equals the fold of pure calls";
      let
        val () = reseed 1000
        val start = noise (40, 30)
        val calls = List.tabulate (1000, fn _ => randomCall ())
        val folded = foldl (fn ((pure, _), img) => pure img) start calls
        val batched = R.withCanvas start (fn c => app (fn (_, canvas) => canvas c) calls)
      in
        check "1000 random shapes" (sameImg (folded, batched));
        check "and the batch changed the picture" (not (sameImg (start, batched)))
      end
    end

  (* ==================================================================== *)
  (* Row 7: modes, blits, crop                                             *)
  (* ==================================================================== *)

  fun modeTests () =
    let
      val () = reseed 7
      val base = noise (24, 20)
      val dark = R.blank (24, 20) black
      fun over img f = R.withCanvas img (fn c => (C.setMode c R.Over; f c))
    in
      section "modes";
      check "a new canvas is in Src mode"
        (let val m = ref R.Over in ignore (R.withCanvas base (fn c => m := C.getMode c)); !m = R.Src end);
      check "setMode / getMode"
        (let val m = ref R.Src
         in ignore (R.withCanvas base (fn c => (C.setMode c R.Over; m := C.getMode c))); !m = R.Over end);

      section "Over with an opaque color equals Src";
      app (fn (name, pure, canvas) =>
             check name (sameImg (pure base red, over base (fn c => canvas c red))))
          modeShapes;

      section "Over with a transparent color changes nothing";
      app (fn (name, _, canvas) =>
             check name (sameImg (base, over base (fn c => canvas c (rgba (9, 9, 9, 0))))))
          modeShapes;

      section "Over blends each pixel of a shape exactly once";
      (* half white over black is grey once and lighter twice *)
      app (fn (name, pure, canvas) =>
             let
               val src = pure (mk (24, 20)) red
               val out = over dark (fn c => canvas c half)
             in
               check name
                 (everywhere out (fn p =>
                    eqPx (I.getPixel out p, if lit src p then grey else black)))
             end)
          modeShapes;
      let val out = over dark (fn c => (C.fillRect c { x = 2, y = 2, w = 5, h = 5 } half;
                                        C.fillRect c { x = 4, y = 4, w = 5, h = 5 } half))
      in
        checkPixel "two shapes blend twice where they overlap" out (5, 5) (rgba (192, 192, 192, 255));
        checkPixel "and once elsewhere" out (2, 2) grey;
        checkPixel "and once elsewhere (second shape)" out (8, 8) grey
      end;
      checkPixel "Src writes the translucent color itself"
        (R.fillRect dark { x = 2, y = 2, w = 5, h = 5 } half) (3, 3) half;
      let val out = R.withCanvas dark (fn c =>
            (C.setMode c R.Over; C.fillRect c { x = 0, y = 0, w = 4, h = 4 } half;
             C.setMode c R.Src; C.fillRect c { x = 2, y = 0, w = 4, h = 4 } half;
             C.setMode c R.Over; C.setPixel c (0, 0) half; C.blendPixel c (1, 0) half))
      in
        checkPixel "mode can change between shapes: Over part" out (1, 1) grey;
        checkPixel "mode can change between shapes: Src part" out (3, 1) half;
        checkPixel "setPixel overwrites even in Over mode" out (0, 0) half;
        checkPixel "blendPixel blends even after a shape wrote the pixel" out (1, 0)
          (rgba (192, 192, 192, 255))
      end;

      section "blitOver";
      let
        val opaque = R.fillCircle (R.blank (9, 7) blue) { cx = 4, cy = 3, r = 2 } green
        val glass = R.blank (9, 7) half
        val clear = R.blank (9, 7) (rgba (200, 100, 50, 0))
        val () = reseed 77
        val mixed = noise (9, 7)
        fun byPixel (img, (dx, dy), src : I.image) =
          R.withCanvas img (fn c =>
            app (fn i => C.blendPixel c (dx + i mod 9, dy + i div 9)
                           (I.getPixel src (i mod 9, i div 9)))
                (List.tabulate (63, fn i => i)))
      in
        check "an opaque source is blit"
          (sameImg (R.blitOver base { dst = (5, 6), src = opaque },
                    R.blit base { dst = (5, 6), src = opaque }));
        check "a transparent source changes nothing"
          (sameImg (R.blitOver base { dst = (5, 6), src = clear }, base));
        checkPixel "a translucent source blends" (R.blitOver dark { dst = (5, 6), src = glass })
          (5, 6) grey;
        checkPixel "and leaves the rest" (R.blitOver dark { dst = (5, 6), src = glass })
          (4, 6) black;
        check "equals blendPixel for every source pixel"
          (List.all (fn d => sameImg (R.blitOver base { dst = d, src = mixed },
                                      byPixel (base, d, mixed)))
             [(5, 6), (~4, ~3), (20, 16), (0, 0), (100, 100), (~9, 0)]);
        check "blit copies alpha too"
          (eqPx (I.getPixel (R.blit dark { dst = (5, 6), src = glass }) (5, 6), half))
      end;

      section "blitRegion";
      let
        val () = reseed 78
        val src = noise (9, 7)
        val all = { x = 0, y = 0, w = 9, h = 7 }
        fun region (d, r) = R.blitRegion base { dst = d, src = src, srcRect = r }
      in
        check "the whole source is blit"
          (List.all (fn d => sameImg (region (d, all), R.blit base { dst = d, src = src }))
             [(3, 4), (~4, ~2), (20, 17), (24, 0)]);
        check "a rectangle beyond the source is the whole source too"
          (sameImg (region ((3, 4), { x = 0, y = 0, w = 99, h = 99 }),
                    R.blit base { dst = (3, 4), src = src }));
        check "a part equals blit of the cropped source"
          (List.all (fn (d, r) =>
               sameImg (region (d, r), R.blit base { dst = d, src = R.crop src r }))
             [((3, 4), { x = 2, y = 1, w = 4, h = 3 }), ((~1, 18), { x = 0, y = 0, w = 9, h = 2 }),
              ((22, 0), { x = 5, y = 5, w = 4, h = 2 }), ((0, 0), { x = 8, y = 6, w = 1, h = 1 })]);
        check "the rectangle's corner lands on dst even when it starts off the source"
          (* source column 0 is rectangle column 2, so it lands on x = 5 *)
          (sameImg (region ((3, 4), { x = ~2, y = ~1, w = 5, h = 4 }),
                    R.blit base { dst = (5, 5), src = R.crop src { x = 0, y = 0, w = 3, h = 3 } }));
        check "an empty or outside rectangle copies nothing"
          (List.all (fn r => sameImg (region ((3, 4), r), base))
             [{ x = 0, y = 0, w = 0, h = 5 }, { x = 0, y = 0, w = 5, h = ~1 },
              { x = 9, y = 0, w = 5, h = 5 }, { x = ~5, y = 0, w = 5, h = 5 },
              { x = 0, y = 7, w = 5, h = 5 }]);
        check "extreme rectangles and offsets do not raise"
          (List.all (fn (d, r) => quiet (fn () => region (d, r)))
             [((maxI, maxI), all), ((minI, minI), all),
              ((0, 0), { x = minI, y = minI, w = maxI, h = maxI }),
              ((maxI, minI), { x = maxI, y = maxI, w = maxI, h = maxI }),
              ((0, 0), { x = minI, y = 0, w = minI, h = 5 })]);
        check "a rectangle spanning the whole int range is the whole source"
          (sameImg (region ((3 - 1000000, 4 - 1000000),
                            { x = ~1000000, y = ~1000000, w = maxI, h = maxI }),
                    R.blit base { dst = (3, 4), src = src }));
        check "blitRegionOver with an opaque source is blitRegion"
          (let val solid = R.blank (9, 7) green
               val a = { dst = (3, 4), src = solid, srcRect = { x = 2, y = 1, w = 4, h = 3 } }
           in sameImg (R.blitRegionOver base a, R.blitRegion base a) end);
        check "blitRegionOver equals blitOver of the cropped source"
          (let val r = { x = 2, y = 1, w = 4, h = 3 }
           in sameImg (R.blitRegionOver base { dst = (3, 4), src = src, srcRect = r },
                       R.blitOver base { dst = (3, 4), src = R.crop src r })
           end);
        check "an inconsistent source is rejected"
          (List.all (fn f => (ignore (f ()); false) handle I.Image _ => true | _ => false)
             (let val bad = { width = 2, height = 2, data = Word8Vector.fromList [0w0] }
              in [fn () => R.blitOver base { dst = (0, 0), src = bad },
                  fn () => R.blitRegion base { dst = (0, 0), src = bad, srcRect = all },
                  fn () => R.blitRegionOver base { dst = (99, 99), src = bad, srcRect = all },
                  fn () => R.crop bad all]
              end))
      end;

      section "crop";
      let
        val () = reseed 79
        val src = noise (9, 7)
        val part = R.crop src { x = 2, y = 1, w = 4, h = 3 }
      in
        checkIntList "size" ([4, 3, 48], [#width part, #height part, Word8Vector.length (#data part)]);
        check "pixels"
          (everywhere part (fn (x, y) => eqPx (I.getPixel part (x, y), I.getPixel src (x + 2, y + 1))));
        check "the whole image" (sameImg (R.crop src { x = 0, y = 0, w = 9, h = 7 }, src));
        check "a larger rectangle is cut down to the image"
          (sameImg (R.crop src { x = ~5, y = ~5, w = 100, h = 100 }, src));
        checkIntList "partly outside: size" ([3, 2],
          let val p = R.crop src { x = 6, y = 5, w = 10, h = 10 } in [#width p, #height p] end);
        checkPixel "partly outside: pixel" (R.crop src { x = 6, y = 5, w = 10, h = 10 }) (2, 1)
          (I.getPixel src (8, 6));
        checkIntList "negative origin: size" ([2, 3],
          let val p = R.crop src { x = ~3, y = ~1, w = 5, h = 4 } in [#width p, #height p] end);
        checkPixel "negative origin: pixel" (R.crop src { x = ~3, y = ~1, w = 5, h = 4 }) (0, 0)
          (I.getPixel src (0, 0));
        check "nothing left is the 0 x 0 image"
          (List.all (fn r => sameImg (R.crop src r, mk (0, 0)))
             [{ x = 9, y = 0, w = 3, h = 3 }, { x = 0, y = 7, w = 3, h = 3 },
              { x = 0, y = 0, w = 0, h = 3 }, { x = 0, y = 0, w = 3, h = ~1 },
              { x = ~3, y = 0, w = 3, h = 3 }, { x = maxI, y = maxI, w = maxI, h = maxI },
              { x = minI, y = minI, w = minI, h = minI }]);
        check "the whole int range is the whole image"
          (sameImg (R.crop src { x = ~1000000, y = ~1000000, w = maxI, h = maxI }, src));
        check "a crop can be encoded and drawn on"
          (quiet (fn () => R.fillRect part { x = 0, y = 0, w = 2, h = 2 } red));
        check "crop then blit back restores the image"
          (sameImg (R.blit src { dst = (2, 1), src = part }, src))
      end
    end

  (* ==================================================================== *)
  (* Row 12: clip rectangle                                                *)
  (* ==================================================================== *)

  fun clipTests () =
    let
      val () = reseed 12
      val base = noise (24, 20)
      val k = { x = 5, y = 4, w = 11, h = 9 }
      fun clipped img r f = R.withCanvas img (fn c => (C.setClip c r; f c))
      fun expected img r (drawn : I.image) = R.blitRegion img { dst = (#x r, #y r), src = drawn, srcRect = r }
      fun clipOf r = let val out = ref k
                     in ignore (R.withCanvas base (fn c => (C.setClip c r; out := C.getClip c))); !out end
      fun same4 ({ x, y, w, h }, (x', y', w', h')) = [x, y, w, h] = [x', y', w', h']
    in
      section "clip: drawing under a clip equals copying the clip region of the unclipped drawing";
      app (fn (name, pure, canvas) =>
             check name
               (List.all (fn color =>
                    sameImg (clipped base k (fn c => canvas c color), expected base k (pure base color)))
                  [red, half]))
          (modeShapes @ blendShapes);
      app (fn (name, pure, canvas) =>
             check (name ^ ", Over mode")
               (sameImg (clipped base k (fn c => (C.setMode c R.Over; canvas c half)),
                         expected base k
                           (R.withCanvas base (fn c => (C.setMode c R.Over; canvas c half))))))
          modeShapes;
      let
        val () = reseed 120
        val src = noise (30, 9)
        val a = { dst = (~3, 6), src = src }
        val b = { dst = (2, 2), src = src, srcRect = { x = 4, y = 1, w = 20, h = 30 } }
      in
        check "blit" (sameImg (clipped base k (fn c => C.blit c a), expected base k (R.blit base a)));
        check "blitOver"
          (sameImg (clipped base k (fn c => C.blitOver c a), expected base k (R.blitOver base a)));
        check "blitRegion"
          (sameImg (clipped base k (fn c => C.blitRegion c b), expected base k (R.blitRegion base b)));
        check "blitRegionOver"
          (sameImg (clipped base k (fn c => C.blitRegionOver c b),
                    expected base k (R.blitRegionOver base b)))
      end;
      let
        val () = reseed 121
        val start = noise (40, 30)
        val calls = List.tabulate (300, fn _ => randomCall ())
        val r = { x = 7, y = 9, w = 21, h = 13 }
        val free = R.withCanvas start (fn c => app (fn (_, canvas) => canvas c) calls)
        val held = clipped start r (fn c => app (fn (_, canvas) => canvas c) calls)
      in
        check "300 random shapes under one clip" (sameImg (held, expected start r free))
      end;

      section "clip rectangle";
      check "a new canvas clips to the whole image"
        (let val out = ref k in ignore (R.withCanvas base (fn c => out := C.getClip c));
           same4 (!out, (0, 0, 24, 20)) end);
      check "getClip returns what was set" (same4 (clipOf k, (5, 4, 11, 9)));
      check "the clip is cut down to the image"
        (same4 (clipOf { x = ~5, y = 15, w = 12, h = 50 }, (0, 15, 7, 5)));
      check "the whole int range is the whole image"
        (same4 (clipOf { x = ~1000000, y = ~1000000, w = maxI, h = maxI }, (0, 0, 24, 20)));
      check "empty clips read as 0,0,0,0"
        (List.all (fn r => same4 (clipOf r, (0, 0, 0, 0)))
           [{ x = 3, y = 3, w = 0, h = 5 }, { x = 3, y = 3, w = 5, h = ~1 },
            { x = 24, y = 0, w = 5, h = 5 }, { x = 0, y = ~9, w = 5, h = 9 },
            { x = maxI, y = maxI, w = maxI, h = maxI }]);
      check "an empty clip stops all drawing"
        (sameImg (base, clipped base { x = 3, y = 3, w = 0, h = 5 } (fn c =>
           (app (fn (_, _, canvas) => canvas c red) (modeShapes @ blendShapes);
            C.blit c { dst = (0, 0), src = R.blank (24, 20) green }))));
      check "setClip replaces the clip rather than intersecting"
        (same4 (let val out = ref k
                in ignore (R.withCanvas base (fn c =>
                     (C.setClip c { x = 0, y = 0, w = 4, h = 4 };
                      C.setClip c { x = 10, y = 10, w = 4, h = 4 }; out := C.getClip c)));
                   !out end, (10, 10, 4, 4)));
      check "resetClip restores the whole image"
        (sameImg (R.fillRect base { x = 0, y = 0, w = 24, h = 20 } red,
                  R.withCanvas base (fn c =>
                    (C.setClip c k; C.resetClip c;
                     C.fillRect c { x = 0, y = 0, w = 24, h = 20 } red))));
      let val out = clipped (mk (24, 20)) k (fn c => C.fillRect c { x = ~1000000, y = ~1000000, w = maxI, h = maxI } red)
      in
        checkInt "a huge fill under a clip sets w * h pixels" (99, countLit out);
        checkPixel "first clipped pixel" out (5, 4) red;
        checkPixel "last clipped pixel" out (15, 12) red;
        checkPixel "just outside" out (16, 12) transparent
      end;
      check "getPixel ignores the clip"
        (let val seen = ref NONE
         in ignore (clipped (R.blank (24, 20) green) k (fn c => seen := C.getPixel c (0, 0)));
            case !seen of SOME p => eqPx (p, green) | NONE => false end)
    end

  (* ==================================================================== *)
  (* Row 13: more shapes                                                   *)
  (* ==================================================================== *)

  val newScenes : (string * (unit -> I.image)) list =
    [ ("polygon", fn () => R.polygon (mk (12, 8)) [(1, 1), (10, 2), (6, 6)] red),
      ("roundRect", fn () =>
         R.roundRect (mk (16, 11)) { x = 1, y = 1, w = 14, h = 9, radius = 3 } red),
      ("fillRoundRect", fn () =>
         R.fillRoundRect (mk (16, 11)) { x = 1, y = 1, w = 14, h = 9, radius = 3 } red),
      ("roundRect, radius limited", fn () =>
         R.roundRect (mk (16, 11)) { x = 1, y = 1, w = 14, h = 9, radius = 99 } red),
      ("pieSlice", fn () =>
         R.pieSlice (mk (15, 15)) { cx = 7, cy = 7, r = 6, startAngle = 0.3, endAngle = 1.9 } red),
      ("pieSlice, more than half", fn () =>
         R.pieSlice (mk (15, 15)) { cx = 7, cy = 7, r = 6, startAngle = 1.0, endAngle = 5.5 } red),
      ("chord", fn () =>
         R.chord (mk (15, 15)) { cx = 7, cy = 7, r = 6, startAngle = 0.2, endAngle = 2.9 } red),
      ("chord, more than half", fn () =>
         R.chord (mk (15, 15)) { cx = 7, cy = 7, r = 6, startAngle = 1.0, endAngle = 5.5 } red),
      ("ellipseArc", fn () =>
         R.ellipseArc (mk (19, 11))
           { cx = 9, cy = 5, rx = 8, ry = 4, startAngle = 0.2, endAngle = 2.0 } red),
      ("fillPath, star, NonZero", fn () => R.fillPath (mk (20, 20)) (path R.NonZero [star]) red),
      ("fillPath, star, EvenOdd", fn () => R.fillPath (mk (20, 20)) (path R.EvenOdd [star]) red),
      ("strokePolyline, miter join", fn () =>
         R.strokePolyline (mk (18, 16)) (pen (4.0, R.ButtCap, R.MiterJoin))
           [(2.0, 3.0), (13.0, 3.0), (13.0, 14.0)] red),
      ("strokePolyline, bevel join", fn () =>
         R.strokePolyline (mk (18, 16)) (pen (4.0, R.ButtCap, R.BevelJoin))
           [(2.0, 3.0), (13.0, 3.0), (13.0, 14.0)] red),
      ("strokePolyline, round join", fn () =>
         R.strokePolyline (mk (18, 16)) (pen (4.0, R.ButtCap, R.RoundJoin))
           [(2.0, 3.0), (13.0, 3.0), (13.0, 14.0)] red),
      ("strokePolyline, round caps", fn () =>
         R.strokePolyline (mk (20, 10)) (pen (6.0, R.RoundCap, R.MiterJoin))
           [(6.0, 5.0), (14.0, 5.0)] red),
      ("strokePolyline, sharp miter", fn () =>
         R.strokePolyline (mk (24, 20)) (pen (3.0, R.ButtCap, R.MiterJoin))
           [(3.0, 17.0), (12.0, 4.0), (21.0, 17.0)] red),
      ("thickLine, width 3", fn () =>
         R.thickLine (mk (16, 12)) { x0 = 2, y0 = 2, x1 = 13, y1 = 9, width = 3 } red),
      ("strokePolygon, width 3, bevel", fn () =>
         R.strokePolygon (mk (16, 12)) { width = 3, join = R.BevelJoin }
           [(3, 3), (12, 3), (12, 8), (3, 8)] red) ]

  fun shapeTests () =
    let
      val base = mk (25, 25)
      val newGoldens =
       [
        ("polygon",
         ["............",
          ".#####......",
          "..#...#####.",
          "...#.....#..",
          "....#...#...",
          ".....#.#....",
          "......#.....",
          "............"]),
        ("roundRect",
         ["................",
          "...##########...",
          "..#..........#..",
          ".#............#.",
          ".#............#.",
          ".#............#.",
          ".#............#.",
          ".#............#.",
          "..#..........#..",
          "...##########...",
          "................"]),
        ("fillRoundRect",
         ["................",
          "...##########...",
          "..############..",
          ".##############.",
          ".##############.",
          ".##############.",
          ".##############.",
          ".##############.",
          "..############..",
          "...##########...",
          "................"]),
        ("roundRect, radius limited",
         ["................",
          "....########....",
          "..##........##..",
          "..#..........#..",
          ".#............#.",
          ".#............#.",
          ".#............#.",
          "..#..........#..",
          "..##........##..",
          "....########....",
          "................"]),
        ("pieSlice",
         ["...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          ".......#.......",
          ".......####....",
          ".......#######.",
          "......#######..",
          "......######...",
          "......#####....",
          ".....#####.....",
          "..............."]),
        ("pieSlice, more than half",
         ["...............",
          ".....#####.....",
          "....#######....",
          "...#########...",
          "..#########....",
          ".#########.....",
          ".########......",
          ".#######.......",
          ".#######.......",
          ".########......",
          "..#######......",
          "...#######.....",
          "....#######....",
          ".....#####.....",
          "..............."]),
        ("chord",
         ["...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          "...............",
          ".#############.",
          "..###########..",
          "...#########...",
          "....#######....",
          ".....#####.....",
          "..............."]),
        ("chord, more than half",
         ["...............",
          ".....#####.....",
          "....#######....",
          "...#########...",
          "..##########...",
          ".###########...",
          ".##########....",
          ".##########....",
          ".##########....",
          ".##########....",
          "..#########....",
          "...########....",
          "....#######....",
          ".....#####.....",
          "..............."]),
        ("ellipseArc",
         ["...................",
          "...................",
          "...................",
          "...................",
          "...................",
          "...................",
          ".................#.",
          "................#..",
          ".............###...",
          "......#######......",
          "..................."]),
        ("fillPath, star, NonZero",
         ["....................",
          "....................",
          "....................",
          ".........##.........",
          ".........##.........",
          ".........##.........",
          "........####........",
          ".##################.",
          "..################..",
          "....############....",
          ".....##########.....",
          ".......######.......",
          "......########......",
          "......########......",
          "......###..###......",
          ".....###....###.....",
          ".....##......##.....",
          "....................",
          "....................",
          "...................."]),
        ("fillPath, star, EvenOdd",
         ["....................",
          "....................",
          "....................",
          ".........##.........",
          ".........##.........",
          ".........##.........",
          "........####........",
          ".#######....#######.",
          "..######....######..",
          "....###......###....",
          ".....##......##.....",
          "....................",
          "......##....##......",
          "......###..###......",
          "......###..###......",
          ".....###....###.....",
          ".....##......##.....",
          "....................",
          "....................",
          "...................."]),
        ("strokePolyline, miter join",
         ["..................",
          "..#############...",
          "..#############...",
          "..#############...",
          "..#############...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "..................",
          ".................."]),
        ("strokePolyline, bevel join",
         ["..................",
          "..###########.....",
          "..############....",
          "..#############...",
          "..#############...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "..................",
          ".................."]),
        ("strokePolyline, round join",
         ["..................",
          "..############....",
          "..#############...",
          "..#############...",
          "..#############...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "...........####...",
          "..................",
          ".................."]),
        ("strokePolyline, round caps",
         ["....................",
          "....................",
          "....############....",
          "...##############...",
          "...##############...",
          "...##############...",
          "...##############...",
          "....############....",
          "....................",
          "...................."]),
        ("strokePolyline, sharp miter",
         ["........................",
          "........................",
          "...........##...........",
          "...........##...........",
          "..........####..........",
          ".........######.........",
          "........########........",
          "........###..###........",
          ".......####..####.......",
          "......####....####......",
          "......###......###......",
          ".....####......####.....",
          "....####........####....",
          "....###..........###....",
          "...####..........####...",
          "..####............####..",
          "..###..............###..",
          "........................",
          "........................",
          "........................"]),
        ("thickLine, width 3",
         ["................",
          "...#............",
          "..###...........",
          ".######.........",
          "...#####........",
          "....######......",
          "......######....",
          "........#####...",
          ".........######.",
          "...........###..",
          "............#...",
          "................"]),
        ("strokePolygon, width 3, bevel",
         ["................",
          "................",
          "...##########...",
          "..############..",
          "..############..",
          "..###......###..",
          "..###......###..",
          "..############..",
          "..############..",
          "...##########...",
          "................",
          "................"])
       ]
      fun pie (s, e) = R.pieSlice base { cx = 12, cy = 12, r = 9, startAngle = s, endAngle = e } red
      fun cho (s, e) = R.chord base { cx = 12, cy = 12, r = 9, startAngle = s, endAngle = e } red
      fun arc (s, e) = R.arc base { cx = 12, cy = 12, r = 9, startAngle = s, endAngle = e } red
      val disk = R.fillCircle base { cx = 12, cy = 12, r = 9 } red
      val sweeps = [(0.3, 1.9), (1.0, 5.5), (~2.0, 0.4), (3.0, 3.2), (0.1, 6.2), (4.0, 9.0)]
    in
      section "golden framebuffers of the new shapes";
      checkInt "one golden per scene" (length newScenes, length newGoldens);
      ListPair.app
        (fn ((name, draw), (name', expected)) =>
           (checkString ("golden name: " ^ name) (name', name);
            checkStringList ("golden: " ^ name) (expected, grid (draw ()))))
        (newScenes, newGoldens);

      section "polygon";
      check "is polyline back to the first point"
        (List.all (fn pts => sameImg (R.polygon base pts red, R.polyline base (pts @ [hd pts]) red))
           [[(1, 1), (20, 4), (9, 22)], [(3, 3), (20, 20)], [(~5, 2), (30, 9), (12, 40), (0, 0)]]);
      check "of three points is triangle"
        (sameImg (R.polygon base [(1, 1), (20, 4), (9, 22)] red,
                  R.triangle base ((1, 1), (20, 4), (9, 22)) red));
      checkInt "of no points draws nothing" (0, countLit (R.polygon base [] red));
      check "of one point is that pixel"
        (sameImg (R.polygon base [(4, 5)] red, R.setPixel base (4, 5) red));
      check "of two points is line"
        (sameImg (R.polygon base [(3, 3), (20, 9)] red,
                  R.line base { x0 = 3, y0 = 3, x1 = 20, y1 = 9 } red));
      check "lies inside fillPolygon"
        (within (R.polygon base [(1, 1), (22, 20), (22, 2), (2, 21)] red,
                 R.fillPolygon base [(1, 1), (22, 20), (22, 2), (2, 21)] red));

      section "roundRect";
      check "radius 0 is rect"
        (List.all (fn (x, y, w, h) =>
             sameImg (R.roundRect base { x = x, y = y, w = w, h = h, radius = 0 } red,
                      R.rect base { x = x, y = y, w = w, h = h } red))
           [(2, 3, 15, 9), (0, 0, 25, 25), (~4, 20, 12, 12), (5, 5, 1, 1), (5, 5, 1, 9), (5, 5, 2, 2)]);
      check "fill of radius 0 is fillRect"
        (List.all (fn (x, y, w, h) =>
             sameImg (R.fillRoundRect base { x = x, y = y, w = w, h = h, radius = 0 } red,
                      R.fillRect base { x = x, y = y, w = w, h = h } red))
           [(2, 3, 15, 9), (0, 0, 25, 25), (~4, 20, 12, 12), (5, 5, 1, 1), (5, 5, 1, 9), (5, 5, 2, 2)]);
      check "a negative radius is radius 0"
        (sameImg (R.roundRect base { x = 2, y = 3, w = 15, h = 9, radius = ~7 } red,
                  R.rect base { x = 2, y = 3, w = 15, h = 9 } red));
      check "a square of side 2r+1 is circle, r = 0..11"
        (List.all (fn r =>
             sameImg (R.roundRect base { x = 12 - r, y = 12 - r, w = 2 * r + 1, h = 2 * r + 1, radius = r } red,
                      R.circle base { cx = 12, cy = 12, r = r } red))
           (List.tabulate (12, fn r => r)));
      check "a filled square of side 2r+1 is fillCircle, r = 0..11"
        (List.all (fn r =>
             sameImg (R.fillRoundRect base { x = 12 - r, y = 12 - r, w = 2 * r + 1, h = 2 * r + 1, radius = r } red,
                      R.fillCircle base { cx = 12, cy = 12, r = r } red))
           (List.tabulate (12, fn r => r)));
      check "the radius is limited to (min (w, h) - 1) div 2"
        (List.all (fn (w, h) =>
             sameImg (R.fillRoundRect base { x = 2, y = 2, w = w, h = h, radius = 1000000 } red,
                      R.fillRoundRect base { x = 2, y = 2, w = w, h = h,
                                             radius = (Int.min (w, h) - 1) div 2 } red)
             andalso
             sameImg (R.roundRect base { x = 2, y = 2, w = w, h = h, radius = maxI } red,
                      R.roundRect base { x = 2, y = 2, w = w, h = h,
                                         radius = (Int.min (w, h) - 1) div 2 } red))
           [(20, 9), (9, 20), (8, 8), (2, 15), (1, 1)]);
      check "the fill contains the outline, and they share their extent"
        (List.all (fn radius =>
             let
               val rr = { x = 3, y = 2, w = 18, h = 13, radius = radius }
               val outline = R.roundRect base rr red
               val fill = R.fillRoundRect base rr red
             in
               within (outline, fill)
               andalso within (fill, R.fillRect base { x = 3, y = 2, w = 18, h = 13 } red)
               andalso lit outline (3, 8) andalso lit outline (20, 8)
               andalso lit outline (11, 2) andalso lit outline (11, 14)
               andalso (radius = 0) <> not (lit fill (3, 2))
             end)
           [0, 1, 2, 3, 4, 5, 6]);
      check "the fill is the outline plus what it encloses"
        (* a row of the fill runs between the outline's first and last pixel *)
        (let
           val rr = { x = 3, y = 2, w = 18, h = 13, radius = 5 }
           val outline = R.roundRect base rr red
           val fill = R.fillRoundRect base rr red
           fun row y =
             let val xs = List.filter (fn x => lit outline (x, y)) (List.tabulate (25, fn x => x))
             in List.all (fn x => lit fill (x, y) =
                                  (not (null xs) andalso x >= hd xs andalso x <= List.last xs))
                  (List.tabulate (25, fn x => x))
             end
         in List.all row (List.tabulate (25, fn y => y)) end);
      check "is symmetric left to right and top to bottom"
        (let val img = R.roundRect base { x = 2, y = 4, w = 21, h = 17, radius = 6 } red
         in everywhere img (fn (x, y) => lit img (x, y) = lit img (24 - x, y)
                                         andalso lit img (x, y) = lit img (x, 24 - y)) end);
      check "w <= 0 or h <= 0 draws nothing"
        (List.all (fn (w, h) =>
             countLit (R.roundRect base { x = 3, y = 3, w = w, h = h, radius = 2 } red) = 0
             andalso countLit (R.fillRoundRect base { x = 3, y = 3, w = w, h = h, radius = 2 } red) = 0)
           [(0, 5), (5, 0), (~3, 5), (5, ~3)]);
      checkInt "a huge filled one covers the canvas"
        (625, countLit (R.fillRoundRect base { x = ~500, y = ~500, w = 1025, h = 1025, radius = 100 } red));
      checkInt "one wholly off the canvas draws nothing, whatever its size"
        (0, countLit (R.fillRoundRect base { x = maxI - 5, y = 0, w = maxI, h = maxI, radius = maxI } red));
      check "sizes up to the int limit do not raise"
        (countLit (R.roundRect base { x = 3, y = ~1000000, w = 5, h = maxI, radius = 2 } red) = 50
         andalso countLit (R.fillRoundRect base { x = ~1000000, y = 3, w = maxI, h = 9, radius = 4 } red)
                 = 225);

      section "pieSlice";
      check "a full turn is fillCircle" (sameImg (pie (0.0, 2.0 * pi), disk));
      check "more than a turn is fillCircle" (sameImg (pie (~1.0, 30.0), disk));
      check "lies inside fillCircle" (List.all (fn s => within (pie s, disk)) sweeps);
      check "contains the matching arc" (List.all (fn s => within (arc s, pie s)) sweeps);
      check "always has the center pixel" (List.all (fn s => lit (pie s) (12, 12)) sweeps);
      checkInt "end before start draws nothing" (0, countLit (pie (2.0, 1.0)));
      checkInt "not even the center" (0, countLit (pie (2.0, 1.99)));
      check "two halves with a little overlap make the disk"
        (sameImg (R.pieSlice (pie (~0.1, pi + 0.1))
                    { cx = 12, cy = 12, r = 9, startAngle = pi - 0.1, endAngle = 2.0 * pi + 0.1 } red,
                  disk));
      check "0.1 .. pi/2 - 0.1 is the lower right quarter"
        (let val q = pie (0.1, pi / 2.0 - 0.1)
         in lit q (16, 16) andalso not (lit q (8, 16)) andalso not (lit q (8, 8))
            andalso not (lit q (16, 8))
            andalso everywhere q (fn (x, y) => not (lit q (x, y)) orelse (x >= 12 andalso y >= 12))
         end);
      check "a quarter has about a quarter of the pixels"
        (let val n = countLit (pie (0.0, pi / 2.0)) and all = countLit disk
         in 4 * n > all andalso 4 * n < all + 4 * 12 end);
      check "r = 0 is the center pixel"
        (sameImg (R.pieSlice base { cx = 4, cy = 5, r = 0, startAngle = 1.0, endAngle = 2.0 } red,
                  R.setPixel base (4, 5) red));
      checkInt "r < 0 draws nothing"
        (0, countLit (R.pieSlice base { cx = 4, cy = 5, r = ~1, startAngle = 0.0, endAngle = 7.0 } red));
      checkInt "off the canvas draws nothing"
        (0, countLit (R.pieSlice base { cx = ~50, cy = 5, r = 9, startAngle = 0.0, endAngle = 7.0 } red));
      checkInt "a huge slice covers the canvas"
        (625, countLit (R.pieSlice base { cx = ~3, cy = ~3, r = 100000,
                                          startAngle = ~0.1, endAngle = pi / 2.0 + 0.1 } red));
      checkInt "NaN angles draw nothing" (0, countLit (pie (0.0 / 0.0, 1.0)));

      section "chord";
      check "a full turn is fillCircle" (sameImg (cho (0.0, 2.0 * pi), disk));
      check "lies inside fillCircle" (List.all (fn s => within (cho s, disk)) sweeps);
      check "contains the matching arc" (List.all (fn s => within (arc s, cho s)) sweeps);
      check "0 .. pi is the lower half of the disk"
        (sameImg (cho (0.0, pi), mask (25, 25) (fn (x, y) => lit disk (x, y) andalso y >= 12)));
      check "pi/2 .. 3pi/2 is the left half of the disk"
        (sameImg (cho (pi / 2.0, 1.5 * pi), mask (25, 25) (fn (x, y) => lit disk (x, y) andalso x <= 12)));
      check "a wider sweep with the same middle contains a narrower one"
        (within (cho (1.0, 2.0), cho (0.5, 2.5)) andalso within (cho (0.5, 2.5), cho (~0.5, 3.5))
         andalso within (cho (~0.5, 3.5), cho (~1.5, 4.5)));
      check "the pixel counts grow with the sweep"
        (let val ns = map (fn h => countLit (cho (1.5 - h, 1.5 + h))) [0.5, 1.0, 1.5, 2.0, 2.5, 3.0]
         in ListPair.all (op <) (ns, tl ns) andalso List.last ns < countLit disk end);
      check "a small sweep leaves the center out, a large one has it"
        (not (lit (cho (0.3, 1.9)) (12, 12)) andalso lit (cho (1.0, 5.5)) (12, 12));
      checkInt "end before start draws nothing" (0, countLit (cho (2.0, 1.0)));
      checkInt "r < 0 draws nothing"
        (0, countLit (R.chord base { cx = 4, cy = 5, r = ~1, startAngle = 0.0, endAngle = 7.0 } red));
      check "r = 0 is the center pixel when the arc reaches it"
        (sameImg (R.chord base { cx = 4, cy = 5, r = 0, startAngle = ~1.0, endAngle = 1.0 } red,
                  R.setPixel base (4, 5) red));
      checkInt "NaN angles draw nothing" (0, countLit (cho (0.0, 0.0 / 0.0)));

      section "ellipseArc";
      let
        fun ea (s, e) = R.ellipseArc base { cx = 12, cy = 12, rx = 11, ry = 6, startAngle = s, endAngle = e } red
        val whole = R.ellipse base { cx = 12, cy = 12, rx = 11, ry = 6 } red
      in
        check "a full turn is ellipse" (sameImg (ea (0.0, 2.0 * pi), whole));
        check "lies on the ellipse" (List.all (fn s => within (ea s, whole)) sweeps);
        check "0.1 .. pi/2 - 0.1 is the lower right quarter"
          (let val q = ea (0.1, pi / 2.0 - 0.1)
           in countLit q > 5
              andalso everywhere q (fn (x, y) => not (lit q (x, y)) orelse (x > 12 andalso y > 12))
           end);
        checkPixel "pi/2 is the bottom" (ea (pi / 2.0 - 0.05, pi / 2.0 + 0.05)) (12, 18) red;
        checkPixel "pi is the left" (ea (pi - 0.05, pi + 0.05)) (1, 12) red;
        checkPixel "0 is the right" (ea (~0.05, 0.05)) (23, 12) red;
        check "the four quarters with a little overlap make the ellipse"
          (sameImg (foldl (fn ((s, e), img) =>
                             R.ellipseArc img { cx = 12, cy = 12, rx = 11, ry = 6,
                                                startAngle = s, endAngle = e } red)
                      base
                      [(~0.1, pi / 2.0 + 0.1), (pi / 2.0 - 0.1, pi + 0.1),
                       (pi - 0.1, 1.5 * pi + 0.1), (1.5 * pi - 0.1, 2.0 * pi + 0.1)],
                    whole));
        check "angles are those of the unstretched circle"
          (* at pi/4 the point is (rx, ry) / sqrt 2 from the center, not on the diagonal *)
          (let val q = ea (pi / 4.0 - 0.08, pi / 4.0 + 0.08)
           in lit q (20, 16) andalso not (lit q (17, 17)) end);
        check "with rx = ry it is arc"
          (List.all (fn (s, e) =>
               sameImg (R.ellipseArc base { cx = 12, cy = 12, rx = 8, ry = 8, startAngle = s, endAngle = e } red,
                        R.arc base { cx = 12, cy = 12, r = 8, startAngle = s, endAngle = e } red))
             sweeps);
        checkInt "end before start draws nothing" (0, countLit (ea (2.0, 1.0)));
        checkInt "a negative radius draws nothing"
          (0, countLit (R.ellipseArc base { cx = 12, cy = 12, rx = ~1, ry = 6,
                                            startAngle = 0.0, endAngle = 7.0 } red));
        check "a flat ellipse: the right half of the row"
          (sameImg (R.ellipseArc base { cx = 12, cy = 12, rx = 5, ry = 0,
                                        startAngle = ~1.0, endAngle = 1.0 } red,
                    R.line base { x0 = 12, y0 = 12, x1 = 17, y1 = 12 } red))
      end
    end

  (* ==================================================================== *)
  (* Row 9: fillPath                                                       *)
  (* ==================================================================== *)

  (* Winding number at a point, straight from the definition: edges crossing
     the row of the point at or left of it count +1 going down, -1 going up. *)
  fun windingAt (contours : (real * real) list list) (px : real, py : real) =
    let
      fun edge ((x0, y0), (x1, y1)) =
        if y0 <= py andalso py < y1
        then (if (py - y0) * (x1 - x0) <= (px - x0) * (y1 - y0) then 1 else 0)
        else if y1 <= py andalso py < y0
        then (if (py - y1) * (x0 - x1) <= (px - x1) * (y0 - y1) then ~1 else 0)
        else 0
      fun contour [] = 0
        | contour (pts as first :: _) =
            let
              fun go (p :: (rest as q :: _), acc) = go (rest, acc + edge (p, q))
                | go ([p], acc) = acc + edge (p, first)
                | go ([], acc) = acc
            in go (pts, 0) end
    in foldl (fn (c, acc) => acc + contour c) 0 contours end

  fun reference (w, h) rule contours =
    mask (w, h) (fn (x, y) =>
      let val n = windingAt contours (real x + 0.5, real y + 0.5)
      in case rule of R.EvenOdd => n mod 2 <> 0 | R.NonZero => n <> 0 end)

  fun pathTests () =
    let
      val base = mk (20, 20)
      fun fill rule contours = R.fillPath base (path rule contours) red
      fun rectIs (b, r) =
        sameImg (fill R.NonZero [box b], R.fillRect base r red)
        andalso sameImg (fill R.EvenOdd [box b], R.fillRect base r red)
      val outer = box (2.0, 2.0, 18.0, 18.0)
      val inner = box (6.0, 6.0, 14.0, 14.0)
    in
      section "fillPath: rectangles and the pixel-center rule";
      check "whole-number corners give fillRect"
        (rectIs ((3.0, 2.0, 10.0, 7.0), { x = 3, y = 2, w = 7, h = 5 }));
      check "a pixel is set when its center is inside"
        (rectIs ((0.6, 0.6, 3.4, 3.4), { x = 1, y = 1, w = 2, h = 2 }));
      check "a center on the left or top edge is inside, on the right or bottom edge outside"
        (rectIs ((0.5, 0.5, 3.5, 3.5), { x = 0, y = 0, w = 3, h = 3 }));
      check "a rectangle between centers sets nothing"
        (countLit (fill R.NonZero [box (1.6, 1.6, 2.4, 2.4)]) = 0);
      check "coordinates are rounded to 1/256"
        (rectIs ((1.0, 1.0, 2.501, 3.0), { x = 1, y = 1, w = 1, h = 2 })
         andalso rectIs ((1.0, 1.0, 2.503, 3.0), { x = 1, y = 1, w = 2, h = 2 }));
      check "the direction of the contour does not matter"
        (sameImg (fill R.NonZero [rev (box (3.0, 2.0, 10.0, 7.0))], fill R.NonZero [box (3.0, 2.0, 10.0, 7.0)])
         andalso sameImg (fill R.EvenOdd [rev star], fill R.EvenOdd [star])
         andalso sameImg (fill R.NonZero [rev star], fill R.NonZero [star]));
      check "nor does the starting point"
        (sameImg (fill R.NonZero [tl star @ [hd star]], fill R.NonZero [star]));
      check "a closing point repeated at the end changes nothing"
        (sameImg (fill R.NonZero [star @ [hd star]], fill R.NonZero [star]));

      section "fillPath: fill rules";
      checkPixel "EvenOdd: the middle of the star is a hole" (fill R.EvenOdd [star]) (10, 10) transparent;
      checkPixel "NonZero: the middle of the star is filled" (fill R.NonZero [star]) (10, 10) red;
      check "the rules agree on the points of the star"
        (lit (fill R.EvenOdd [star]) (10, 4) andalso lit (fill R.NonZero [star]) (10, 4));
      check "EvenOdd: a contour inside another is a hole"
        (sameImg (fill R.EvenOdd [outer, inner],
                  R.fillRect (R.fillRect base { x = 2, y = 2, w = 16, h = 16 } red)
                    { x = 6, y = 6, w = 8, h = 8 } transparent));
      check "EvenOdd: so is one going the other way"
        (sameImg (fill R.EvenOdd [outer, rev inner], fill R.EvenOdd [outer, inner]));
      check "NonZero: a contour inside another going the same way is filled"
        (sameImg (fill R.NonZero [outer, inner], fill R.NonZero [outer]));
      check "NonZero: going the other way it is a hole"
        (sameImg (fill R.NonZero [outer, rev inner], fill R.EvenOdd [outer, inner]));
      check "contour order does not matter"
        (sameImg (fill R.NonZero [rev inner, outer], fill R.NonZero [outer, rev inner]));
      check "NonZero: overlapping contours are their union"
        (sameImg (fill R.NonZero [box (2.0, 2.0, 10.0, 10.0), box (6.0, 6.0, 14.0, 14.0)],
                  R.fillRect (R.fillRect base { x = 2, y = 2, w = 8, h = 8 } red)
                    { x = 6, y = 6, w = 8, h = 8 } red));
      check "EvenOdd: the overlap of two contours is a hole"
        (sameImg (fill R.EvenOdd [box (2.0, 2.0, 10.0, 10.0), box (6.0, 6.0, 14.0, 14.0)],
                  R.fillRect (R.fillRect (R.fillRect base { x = 2, y = 2, w = 8, h = 8 } red)
                                { x = 6, y = 6, w = 8, h = 8 } red)
                    { x = 6, y = 6, w = 4, h = 4 } transparent));

      section "fillPath against a winding-number reference";
      check "star, both rules"
        (sameImg (fill R.EvenOdd [star], reference (20, 20) R.EvenOdd [star])
         andalso sameImg (fill R.NonZero [star], reference (20, 20) R.NonZero [star]));
      let
        val () = reseed 9
        (* vertices on a quarter-pixel grid, so the reference is exact *)
        fun pt () = (real (rnd 140 - 20) / 4.0, real (rnd 140 - 20) / 4.0)
        fun contours () = List.tabulate (1 + rnd 3, fn _ => List.tabulate (3 + rnd 5, fn _ => pt ()))
        val cases = List.tabulate (60, fn _ => contours ())
        fun agree rule = List.all (fn cs =>
          sameImg (R.fillPath (mk (30, 30)) (path rule cs) red, reference (30, 30) rule cs)) cases
      in
        check "60 random paths, EvenOdd" (agree R.EvenOdd);
        check "60 random paths, NonZero" (agree R.NonZero)
      end;

      section "fillPath: shapes that share an edge neither overlap nor leave a gap";
      let
        val a = [(2.0, 2.0), (18.0, 3.5), (7.25, 17.0)]
        val b = [(18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]
        val both = [(2.0, 2.0), (18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]
        val one = fill R.NonZero [both]
        val two = R.fillPath (fill R.NonZero [a]) (path R.NonZero [b]) red
        val blended = R.withCanvas (R.blank (20, 20) black) (fn c =>
          (C.setMode c R.Over; C.fillPath c (path R.NonZero [a]) half;
           C.fillPath c (path R.NonZero [b]) half))
      in
        check "two triangles make the quadrilateral" (sameImg (one, two));
        checkInt "their pixel counts add up"
          (countLit one, countLit (fill R.NonZero [a]) + countLit (fill R.NonZero [b]));
        check "no pixel is blended twice"
          (everywhere blended (fn p => eqPx (I.getPixel blended p, if lit one p then grey else black)))
      end;
      check "a 4 x 4 grid of unit-and-a-half squares tiles exactly"
        (let
           val cells = List.concat (List.tabulate (4, fn i => List.tabulate (4, fn j =>
                         box (1.25 + 1.5 * real i, 2.75 + 1.5 * real j,
                              2.75 + 1.5 * real i, 4.25 + 1.5 * real j))))
           val tiled = R.withCanvas (R.blank (20, 20) black) (fn c =>
             (C.setMode c R.Over; app (fn cell => C.fillPath c (path R.EvenOdd [cell]) half) cells))
           val whole = R.withCanvas (R.blank (20, 20) black) (fn c =>
             (C.setMode c R.Over; C.fillPath c (path R.EvenOdd [box (1.25, 2.75, 7.25, 8.75)]) half))
         in sameImg (tiled, whole) end);

      section "fillPath: degenerate and extreme input";
      check "no contours, empty contours, points and lines draw nothing"
        (List.all (fn cs => countLit (fill R.NonZero cs) = 0 andalso countLit (fill R.EvenOdd cs) = 0
                            andalso sameImg (R.fillPath base (pathAA R.NonZero cs) red, base))
           [[], [[]], [[], []], [[(3.0, 3.0)]], [[(3.0, 3.0), (15.0, 9.0)]],
            [[(3.0, 3.0), (9.0, 6.0), (15.0, 9.0)]], [[(3.0, 3.0), (3.0, 3.0), (3.0, 3.0)]],
            [[(2.0, 5.5), (17.0, 5.5), (9.0, 5.5)]]]);
      check "a contour with a NaN or infinite coordinate is ignored, the others are drawn"
        (List.all (fn bad =>
             sameImg (fill R.NonZero [[(1.0, 1.0), (bad, 5.0), (9.0, 19.0)], inner], fill R.NonZero [inner])
             andalso sameImg (R.fillPath base (pathAA R.EvenOdd [inner, [(1.0, bad), (15.0, 5.0), (9.0, 19.0)]]) red,
                              R.fillPath base (pathAA R.EvenOdd [inner]) red))
           [0.0 / 0.0, 1.0 / 0.0, ~1.0 / 0.0]);
      check "huge coordinates are limited, not an error"
        (List.all (fn v =>
             countLit (fill R.NonZero [box (~ v, ~ v, v, v)]) = 400
             andalso countLit (R.fillPath base (pathAA R.NonZero [box (~ v, ~ v, v, v)]) red) = 400)
           [1E6, 1E9, 1.5E9, 1E30, 1E300]);
      check "a huge triangle keeps its edge where it belongs"
        (* the edge from (-1e6, -1e6) to (1e6, 1e6) is the diagonal of the canvas; centers
           on it belong to the area on their right, which is outside *)
        (sameImg (fill R.NonZero [[(~1E6, ~1E6), (1E6, 1E6), (~1E6, 1E6)]],
                  mask (20, 20) (fn (x, y) => x < y)));
      check "a path wholly off the canvas draws nothing"
        (countLit (fill R.NonZero [box (25.0, 3.0, 90.0, 9.0)]) = 0
         andalso countLit (fill R.NonZero [box (3.0, ~90.0, 9.0, ~0.6)]) = 0
         andalso sameImg (R.fillPath base (pathAA R.NonZero [box (~9.0, 3.0, ~0.01, 9.0)]) red, base));
      check "a path partly off the canvas is the visible part of the whole"
        (List.all (fn rule =>
             sameImg (R.fillPath base (path rule [map (fn (x, y) => (x - 6.0, y - 7.0)) star]) red,
                      R.crop (R.fillPath (mk (40, 40)) (path rule [star]) red) { x = 6, y = 7, w = 20, h = 20 }))
           [R.EvenOdd, R.NonZero])
    end

  (* ==================================================================== *)
  (* Row 11 (first part): exact-area coverage in fillPath                  *)
  (* ==================================================================== *)

  fun coverageTests () =
    let
      val dark = R.blank (22, 21) black
      (* white over black: the red channel of a pixel is its coverage *)
      fun cov rule contours = R.fillPath dark (pathAA rule contours) white
      fun area img = real (sumRed img) / 255.0
      fun shoelace (pts : (real * real) list) =
        let
          val shifted = tl pts @ [hd pts]
        in Real.abs (ListPair.foldl (fn ((x0, y0), (x1, y1), acc) => acc + (x0 * y1 - x1 * y0))
                       0.0 (pts, shifted)) / 2.0
        end
      fun within1pc name (expected, actual) = checkRealTol (expected / 100.0) name (expected, actual)
      val rect = box (2.25, 3.5, 10.75, 8.0)
      val tri = [(1.0, 1.0), (17.0, 2.0), (5.0, 15.0)]
      val r = 7.3 and ox = 10.2 and oy = 9.9
      val circle = List.tabulate (64, fn i =>
        let val t = 2.0 * pi * real i / 64.0 in (ox + r * Math.cos t, oy + r * Math.sin t) end)
    in
      section "anti-aliased fillPath: coverage is the covered area";
      let val img = cov R.NonZero [rect]
      in
        within1pc "rectangle: summed coverage is its area" (38.25, area img);
        checkIntList "rectangle: coverage of edge, corner, inside and outside pixels"
          ([191, 191, 128, 255, 96, 191, 255, 0, 0, 0, 0],
           map (redAt img) [(2, 5), (10, 5), (5, 3), (5, 7), (2, 3), (10, 7), (5, 5),
                            (1, 5), (11, 5), (5, 2), (5, 8)])
      end;
      within1pc "triangle: summed coverage is its area" (110.0, area (cov R.NonZero [tri]));
      within1pc "triangle: and matches the shoelace formula" (shoelace tri, area (cov R.NonZero [tri]));
      within1pc "disc: summed coverage is the area of its polygon" (shoelace circle, area (cov R.NonZero [circle]));
      within1pc "disc: and within 1% of pi r^2" (pi * r * r, area (cov R.NonZero [circle]));
      check "disc: 255 strictly inside, 0 strictly outside"
        (let
           val img = cov R.NonZero [circle]
           fun dist (x, y) = Math.sqrt ((x - ox) * (x - ox) + (y - oy) * (y - oy))
           fun corners (x, y) = map dist [(real x, real y), (real x + 1.0, real y),
                                          (real x, real y + 1.0), (real x + 1.0, real y + 1.0)]
         in
           everywhere img (fn p =>
             if List.all (fn d => d < r - 0.1) (corners p) then redAt img p = 255
             else if List.all (fn d => d > r + 0.1) (corners p) then redAt img p = 0
             else true)
         end);
      check "whole-number rectangles are exactly fillRect"
        (sameImg (cov R.NonZero [box (3.0, 2.0, 10.0, 7.0)],
                  R.fillRect dark { x = 3, y = 2, w = 7, h = 5 } white));
      check "the direction of the contour does not matter"
        (sameImg (cov R.NonZero [rev tri], cov R.NonZero [tri])
         andalso sameImg (cov R.EvenOdd [rev tri], cov R.EvenOdd [tri]));
      check "the rules agree on a simple shape" (sameImg (cov R.EvenOdd [tri], cov R.NonZero [tri]));
      check "no coverage outside the bounding box"
        (let val img = cov R.NonZero [tri]
         in everywhere img (fn (x, y) => redAt img (x, y) = 0 orelse (x >= 1 andalso x <= 16 andalso y >= 1 andalso y <= 14)) end);

      section "anti-aliased fillPath: fill rules";
      let
        val outer = box (2.0, 2.0, 18.0, 18.0)
        val inner = box (6.5, 6.5, 13.5, 13.5)
        val a = box (2.0, 2.0, 10.0, 10.0) and b = box (6.0, 6.0, 14.0, 14.0)
      in
        checkIntList "EvenOdd hole: inside the hole, on its edge, in the ring"
          ([0, 128, 255], map (redAt (cov R.EvenOdd [outer, inner])) [(10, 10), (6, 10), (4, 10)]);
        checkIntList "NonZero, same direction: no hole"
          ([255, 255, 255], map (redAt (cov R.NonZero [outer, inner])) [(10, 10), (6, 10), (4, 10)]);
        checkIntList "NonZero, opposite direction: hole"
          ([0, 128, 255], map (redAt (cov R.NonZero [outer, rev inner])) [(10, 10), (6, 10), (4, 10)]);
        within1pc "EvenOdd ring area" (256.0 - 49.0, area (cov R.EvenOdd [outer, inner]));
        checkIntList "NonZero: an overlap is covered once" ([255, 255, 255, 0],
          map (redAt (cov R.NonZero [a, b])) [(4, 4), (8, 8), (12, 12), (12, 4)]);
        within1pc "NonZero union area" (64.0 + 64.0 - 16.0, area (cov R.NonZero [a, b]));
        checkIntList "EvenOdd: an overlap is a hole" ([255, 0, 255, 0],
          map (redAt (cov R.EvenOdd [a, b])) [(4, 4), (8, 8), (12, 12), (12, 4)]);
        within1pc "EvenOdd area" (64.0 + 64.0 - 32.0, area (cov R.EvenOdd [a, b]))
      end;

      section "anti-aliased fillPath: consistency";
      check "a mirrored path has mirrored coverage, to within one step"
        (let
           val img = R.fillPath (R.blank (20, 20) black) (pathAA R.NonZero [star]) white
           val flipped = R.fillPath (R.blank (20, 20) black)
                           (pathAA R.NonZero [map (fn (x, y) => (20.0 - x, y)) star]) white
         in everywhere img (fn (x, y) => abs (redAt img (x, y) - redAt flipped (19 - x, y)) <= 1) end);
      check "two shapes sharing an edge cover it as one shape does, to within two steps"
        (let
           val a = [(2.0, 2.0), (18.0, 3.5), (7.25, 17.0)]
           val b = [(18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]
           val ia = cov R.NonZero [a] and ib = cov R.NonZero [b]
           val both = cov R.NonZero [[(2.0, 2.0), (18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]]
         in everywhere both (fn p => abs (redAt ia p + redAt ib p - redAt both p) <= 2) end);
      check "full coverage means the center is inside, and a center inside means some coverage"
        (let
           val soft = R.fillPath (R.blank (20, 20) black) (pathAA R.NonZero [star]) white
           val sharp = R.fillPath (mk (20, 20)) (path R.NonZero [star]) red
         in everywhere soft (fn p => (redAt soft p < 250 orelse lit sharp p)
                                     andalso (redAt soft p > 5 orelse not (lit sharp p))) end);
      checkPixel "a translucent color is scaled by coverage: half of half"
        (R.fillPath (R.blank (4, 4) black) (pathAA R.NonZero [box (0.0, 0.0, 1.5, 1.0)]) half)
        (1, 0) (rgba (64, 64, 64, 255));
      checkPixel "coverage becomes alpha on a transparent image"
        (R.fillPath (mk (4, 4)) (pathAA R.NonZero [box (0.0, 0.0, 1.25, 1.0)]) red) (1, 0)
        (rgba (255, 0, 0, 64));
      check "anti-aliasing blends even in Src mode, and leaves uncovered pixels alone"
        (let val img = R.fillPath (R.blank (4, 4) green) (pathAA R.NonZero [box (0.0, 0.0, 1.5, 1.0)]) red
         in eqPx (I.getPixel img (0, 0), red) andalso eqPx (I.getPixel img (1, 0), rgba (128, 127, 0, 255))
            andalso eqPx (I.getPixel img (2, 0), green) end)
    end

  (* ==================================================================== *)
  (* Row 10: strokes                                                       *)
  (* ==================================================================== *)

  fun strokeTests () =
    let
      val base = mk (24, 20)
      fun rects rs = foldl (fn ((x, y, w, h), img) => R.fillRect img { x = x, y = y, w = w, h = h } red) base rs
      fun stroke p pts = R.strokePolyline base p pts red
      val ell = [(2.0, 3.0), (13.0, 3.0), (13.0, 14.0)]
      val miter = stroke (pen (4.0, R.ButtCap, R.MiterJoin)) ell
      val bevel = stroke (pen (4.0, R.ButtCap, R.BevelJoin)) ell
      val round = stroke (pen (4.0, R.ButtCap, R.RoundJoin)) ell
      fun limited l = stroke { width = 4.0, cap = R.ButtCap, join = R.MiterJoin, miterLimit = l,
                               closed = false, antialias = false } ell
      val square = [(4.0, 4.0), (14.0, 4.0), (14.0, 12.0), (4.0, 12.0)]
      fun closed pts = stroke { width = 2.0, cap = R.RoundCap, join = R.MiterJoin, miterLimit = 10.0,
                                closed = true, antialias = false } pts
      val ring = R.fillRect (rects [(3, 3, 12, 10)]) { x = 5, y = 5, w = 8, h = 6 } transparent
    in
      section "strokePolyline: caps";
      check "butt: a horizontal segment is a rectangle"
        (sameImg (stroke (pen (2.0, R.ButtCap, R.MiterJoin)) [(2.0, 5.0), (10.0, 5.0)], rects [(2, 4, 8, 2)]));
      check "butt: a vertical segment is a rectangle"
        (sameImg (stroke (pen (2.0, R.ButtCap, R.MiterJoin)) [(5.0, 2.0), (5.0, 10.0)], rects [(4, 2, 2, 8)]));
      check "butt: direction does not matter"
        (sameImg (stroke (pen (2.0, R.ButtCap, R.MiterJoin)) [(10.0, 5.0), (2.0, 5.0)], rects [(2, 4, 8, 2)]));
      check "square: half a width longer at each end"
        (sameImg (stroke (pen (2.0, R.SquareCap, R.MiterJoin)) [(2.0, 5.0), (10.0, 5.0)], rects [(1, 4, 10, 2)]));
      let
        val butt = stroke (pen (6.0, R.ButtCap, R.MiterJoin)) [(6.0, 5.0), (14.0, 5.0)]
        val rnd' = stroke (pen (6.0, R.RoundCap, R.MiterJoin)) [(6.0, 5.0), (14.0, 5.0)]
        val sq = stroke (pen (6.0, R.SquareCap, R.MiterJoin)) [(6.0, 5.0), (14.0, 5.0)]
      in
        check "round: between butt and square"
          (within (butt, rnd') andalso within (rnd', sq)
           andalso countLit butt < countLit rnd' andalso countLit rnd' < countLit sq);
        check "round: symmetric end to end and side to side"
          (let val part = R.crop rnd' { x = 0, y = 0, w = 20, h = 10 }
           in countLit part = countLit rnd'
              andalso everywhere part (fn (x, y) => lit part (x, y) = lit part (19 - x, y)
                                                    andalso lit part (x, y) = lit part (x, 9 - y))
           end);
        check "width 6 covers six rows" (sameImg (butt, rects [(6, 2, 8, 6)]))
      end;
      check "a fractional width sets the pixels whose centers it reaches"
        (* 2.5 wide about y = 5.25: from 4.0 to 6.5, so the centers of rows 4 and 5 *)
        (sameImg (stroke (pen (2.5, R.ButtCap, R.MiterJoin)) [(2.0, 5.25), (10.0, 5.25)], rects [(2, 4, 8, 2)]));

      section "strokePolyline: joins";
      check "miter: a right angle is two rectangles" (sameImg (miter, rects [(2, 1, 13, 4), (11, 1, 4, 13)]));
      check "bevel: inside the miter, without its corner, with both segments"
        (within (bevel, miter) andalso not (lit bevel (14, 1))
         andalso within (rects [(2, 1, 11, 4), (11, 3, 4, 11)], bevel));
      check "round: between bevel and miter"
        (within (bevel, round) andalso within (round, miter) andalso not (lit round (14, 1))
         andalso countLit bevel <= countLit round andalso countLit round < countLit miter);
      check "the inner corner is the same for all joins"
        (List.all (fn img => lit img (11, 4) andalso not (lit img (10, 5))) [miter, bevel, round]);
      check "a miter beyond the limit becomes a bevel"
        (sameImg (limited 1.0, bevel) andalso sameImg (limited 1.4, bevel));
      check "a miter within the limit stays"
        (sameImg (limited 1.5, miter) andalso sameImg (limited 100.0, miter));
      check "a NaN miter limit gives a bevel" (sameImg (limited (0.0 / 0.0), bevel));
      check "a straight-on joint needs no join"
        (List.all (fn j =>
             sameImg (stroke (pen (2.0, R.ButtCap, j)) [(2.0, 5.0), (6.0, 5.0), (10.0, 5.0)],
                      rects [(2, 4, 8, 2)]))
           [R.MiterJoin, R.RoundJoin, R.BevelJoin]);
      check "repeated points are dropped"
        (sameImg (stroke (pen (4.0, R.ButtCap, R.MiterJoin))
                    [(2.0, 3.0), (2.0, 3.0), (13.0, 3.0), (13.0, 3.0), (13.0, 3.0), (13.0, 14.0)], miter));
      check "a sharp corner has a long miter and a short bevel"
        (let
           val vee = [(3.0, 17.0), (12.0, 4.0), (21.0, 17.0)]
           val m = stroke (pen (3.0, R.ButtCap, R.MiterJoin)) vee
           val b = stroke (pen (3.0, R.ButtCap, R.BevelJoin)) vee
         in lit m (11, 2) andalso lit m (12, 2) andalso not (lit b (11, 2)) andalso within (b, m)
            andalso everywhere m (fn (x, y) => lit m (x, y) = lit m (23 - x, y))
         end);

      section "strokePolyline: closed paths";
      check "a closed square is a ring" (sameImg (closed square, ring));
      check "caps are not used on a closed path"
        (sameImg (stroke { width = 2.0, cap = R.ButtCap, join = R.MiterJoin, miterLimit = 10.0,
                           closed = true, antialias = false } square, ring));
      check "repeating the first point at the end changes nothing"
        (sameImg (closed (square @ [hd square]), ring));
      check "the starting point does not matter" (sameImg (closed (tl square @ [hd square]), ring));
      check "the open path lacks the closing side"
        (let val opened = stroke (pen (2.0, R.ButtCap, R.MiterJoin)) square
         in within (opened, ring) andalso not (lit opened (3, 8)) andalso lit ring (3, 8) end);

      section "strokePolyline: dots and empty strokes";
      check "square cap on one point is a square"
        (sameImg (stroke (pen (4.0, R.SquareCap, R.MiterJoin)) [(5.0, 5.0)], rects [(3, 3, 4, 4)]));
      checkInt "butt cap on one point draws nothing"
        (0, countLit (stroke (pen (4.0, R.ButtCap, R.MiterJoin)) [(5.0, 5.0)]));
      let val dot = stroke (pen (12.0, R.RoundCap, R.MiterJoin)) [(12.0, 10.0)]
      in
        check "round cap on one point is a disc of the stroke's width"
          (Real.abs (real (countLit dot) - pi * 36.0) < 0.05 * pi * 36.0
           andalso lit dot (6, 10) andalso lit dot (17, 10) andalso lit dot (12, 4) andalso lit dot (12, 15)
           andalso not (lit dot (5, 10)) andalso not (lit dot (18, 10)));
        check "the disc is symmetric"
          (everywhere dot (fn (x, y) => lit dot (x, y) = lit dot (23 - x, y)
                                        andalso lit dot (x, y) = lit dot (x, 19 - y)));
        check "one point repeated is one point"
          (sameImg (stroke (pen (12.0, R.RoundCap, R.MiterJoin)) [(12.0, 10.0), (12.0, 10.0), (12.0, 10.0)], dot));
        check "closed makes no difference to one point"
          (sameImg (stroke { width = 12.0, cap = R.RoundCap, join = R.MiterJoin, miterLimit = 10.0,
                             closed = true, antialias = false } [(12.0, 10.0)], dot))
      end;
      check "no points, or a width that is not above 0, draws nothing"
        (countLit (stroke (pen (4.0, R.RoundCap, R.RoundJoin)) []) = 0
         andalso List.all (fn w => countLit (stroke (pen (w, R.RoundCap, R.RoundJoin)) ell) = 0)
                   [0.0, ~1.0, 0.0 / 0.0, 1.0 / 0.0, ~1.0 / 0.0]);
      check "a NaN or infinite point draws nothing"
        (List.all (fn bad => countLit (stroke (pen (4.0, R.RoundCap, R.RoundJoin))
                                         [(2.0, 3.0), (bad, 3.0), (13.0, 14.0)]) = 0)
           [0.0 / 0.0, 1.0 / 0.0, ~1.0 / 0.0]);
      check "huge widths and coordinates do not raise"
        (List.all (fn (w, v) =>
             List.all (fn (cap, join) =>
                 quiet (fn () => R.strokePolyline base
                                   { width = w, cap = cap, join = join, miterLimit = 10.0,
                                     closed = true, antialias = true }
                                   [(~ v, ~ v), (v, 3.0), (5.0, v), (5.0, v)] red))
               [(R.ButtCap, R.MiterJoin), (R.RoundCap, R.RoundJoin), (R.SquareCap, R.BevelJoin)])
           [(1E300, 1.0), (1.0, 1E300), (1E300, 1E300), (1E9, 1E9), (1E~300, 1E~300), (3.0, 1E18)]);
      checkInt "a stroke far wider than the canvas covers it"
        (480, countLit (stroke (pen (1E6, R.ButtCap, R.MiterJoin)) [(~1E6, 5.0), (1E6, 5.0)]));

      section "strokePolyline: anti-aliased";
      let
        val dark = R.blank (24, 20) black
        fun soft (w, cap, join) pts =
          R.strokePolyline dark { width = w, cap = cap, join = join, miterLimit = 10.0,
                                  closed = false, antialias = true } pts white
        val bar = soft (1.5, R.ButtCap, R.MiterJoin) [(2.0, 5.0), (10.0, 5.0)]
        val dot = soft (12.0, R.RoundCap, R.MiterJoin) [(12.0, 10.0)]
        val slant = soft (3.0, R.ButtCap, R.MiterJoin) [(3.0, 3.0), (19.0, 15.0)]
      in
        checkIntList "a 1.5-wide bar: three quarters of two rows"
          ([191, 191, 0, 0, 0, 0], map (redAt bar) [(5, 4), (5, 5), (5, 3), (5, 6), (1, 4), (10, 5)]);
        checkRealTol 0.12 "the bar's summed coverage is its area" (12.0, real (sumRed bar) / 255.0);
        checkRealTol (0.015 * pi * 36.0) "a round dot's summed coverage is the disc's area"
          (pi * 36.0, real (sumRed dot) / 255.0);
        checkRealTol 0.6 "a slanted segment's summed coverage is length * width"
          (60.0, real (sumRed slant) / 255.0);
        check "whole-number strokes are the same sharp or anti-aliased"
          (sameImg (soft (2.0, R.SquareCap, R.MiterJoin) [(2.0, 5.0), (10.0, 5.0)],
                    R.fillRect dark { x = 1, y = 4, w = 10, h = 2 } white));
        check "a miter corner is covered once, not twice"
          (let val img = soft (4.0, R.ButtCap, R.MiterJoin) ell
           in sameImg (img, R.fillRect (R.fillRect dark { x = 2, y = 1, w = 13, h = 4 } white)
                              { x = 11, y = 1, w = 4, h = 13 } white) end)
      end;

      section "thickLine";
      check "width 1 is line"
        (List.all (fn (x0, y0, x1, y1) =>
             sameImg (R.thickLine base { x0 = x0, y0 = y0, x1 = x1, y1 = y1, width = 1 } red,
                      R.line base { x0 = x0, y0 = y0, x1 = x1, y1 = y1 } red))
           [(2, 3, 20, 3), (5, 1, 5, 18), (1, 1, 22, 17), (20, 2, 3, 15), (~9, 7, 40, 11), (6, 6, 6, 6)]);
      check "width <= 0 draws nothing"
        (List.all (fn w => countLit (R.thickLine base { x0 = 2, y0 = 3, x1 = 20, y1 = 9, width = w } red) = 0)
           [0, ~1, minI]);
      check "a horizontal one is fillRect, widths 2..7"
        (List.all (fn w =>
             sameImg (R.thickLine base { x0 = 3, y0 = 9, x1 = 19, y1 = 9, width = w } red,
                      rects [(3, 9 - w div 2, 17, w)]))
           [2, 3, 4, 5, 6, 7]);
      check "a vertical one is fillRect, widths 2..7"
        (List.all (fn w =>
             sameImg (R.thickLine base { x0 = 11, y0 = 2, x1 = 11, y1 = 16, width = w } red,
                      rects [(11 - w div 2, 2, w, 15)]))
           [2, 3, 4, 5, 6, 7]);
      check "swapping the ends of a horizontal or vertical one changes nothing"
        (sameImg (R.thickLine base { x0 = 19, y0 = 9, x1 = 3, y1 = 9, width = 4 } red, rects [(3, 7, 17, 4)])
         andalso sameImg (R.thickLine base { x0 = 11, y0 = 16, x1 = 11, y1 = 2, width = 3 } red,
                          rects [(10, 2, 3, 15)]));
      check "a single pixel becomes a square of the width"
        (List.all (fn w =>
             sameImg (R.thickLine base { x0 = 9, y0 = 8, x1 = 9, y1 = 8, width = w } red,
                      rects [(9 - w div 2, 8 - w div 2, w, w)]))
           [2, 3, 4, 5]);
      check "a slanted one contains the thin line and has about length * width pixels"
        (let
           val thick = R.thickLine base { x0 = 2, y0 = 2, x1 = 13, y1 = 9, width = 3 } red
           val thin = R.line base { x0 = 2, y0 = 2, x1 = 13, y1 = 9 } red
         in within (thin, thick) andalso abs (countLit thick - 42) <= 4 end);
      check "wider contains narrower"
        (List.all (fn w =>
             within (R.thickLine base { x0 = 2, y0 = 16, x1 = 21, y1 = 3, width = w } red,
                     R.thickLine base { x0 = 2, y0 = 16, x1 = 21, y1 = 3, width = w + 2 } red))
           [1, 2, 3, 4, 5]);
      check "far endpoints and huge widths do not raise"
        (List.all (fn (a, w) => quiet (fn () => R.thickLine base { x0 = a, y0 = a, x1 = maxI, y1 = 3, width = w } red))
           [(minI, 2), (minI, maxI), (0, maxI), (maxI, 5)]);
      checkInt "a huge width covers the canvas"
        (480, countLit (R.thickLine base { x0 = ~5, y0 = 3, x1 = 30, y1 = 3, width = 100000 } red));

      section "strokePolygon";
      let
        val quad = [(3, 3), (12, 3), (12, 8), (3, 8)]
        fun sp (w, j) pts = R.strokePolygon base { width = w, join = j } pts red
        val m = sp (3, R.MiterJoin) quad and b = sp (3, R.BevelJoin) quad and r = sp (3, R.RoundJoin) quad
      in
        check "width 1 is polygon"
          (List.all (fn pts => List.all (fn j => sameImg (sp (1, j) pts, R.polygon base pts red))
                                 [R.MiterJoin, R.RoundJoin, R.BevelJoin])
             [quad, [(1, 1), (20, 4), (9, 18)], [(3, 3), (20, 9)], [(4, 5)], []]);
        check "width <= 0 draws nothing" (countLit (sp (0, R.MiterJoin) quad) = 0 andalso countLit (sp (~3, R.MiterJoin) quad) = 0);
        check "miter: a rectangle becomes a ring three pixels thick"
          (sameImg (m, R.fillRect (rects [(2, 2, 12, 8)]) { x = 5, y = 5, w = 6, h = 2 } transparent));
        check "bevel: the ring without its corner pixels"
          (within (b, m) andalso List.all (fn p => lit m p andalso not (lit b p)) [(2, 2), (13, 2), (2, 9), (13, 9)]
           andalso countLit m - countLit b = 4);
        check "round: between bevel and miter" (within (b, r) andalso within (r, m));
        check "every join contains the thin polygon"
          (List.all (fn img => within (R.polygon base quad red, img)) [m, b, r]);
        check "the starting point does not matter" (sameImg (sp (3, R.MiterJoin) (tl quad @ [hd quad]), m));
        check "two points are thickLine"
          (sameImg (sp (3, R.MiterJoin) [(3, 9), (19, 9)],
                    R.thickLine base { x0 = 3, y0 = 9, x1 = 19, y1 = 9, width = 3 } red));
        check "one point is a square of the width" (sameImg (sp (3, R.RoundJoin) [(9, 8)], rects [(8, 7, 3, 3)]));
        checkInt "no points draw nothing" (0, countLit (sp (3, R.MiterJoin) []))
      end
    end

  (* ==================================================================== *)
  (* Row 11 (second part): anti-aliased outlines                           *)
  (* ==================================================================== *)

  fun outlineTests () =
    let
      val dark = R.blank (41, 41) black
      fun wu (x0, y0, x1, y1) = R.lineAA dark { x0 = x0, y0 = y0, x1 = x1, y1 = y1 } white
      fun plain (x0, y0, x1, y1) = R.line dark { x0 = x0, y0 = y0, x1 = x1, y1 = y1 } white
      fun colSum img x = foldl (fn (y, s) => s + redAt img (x, y)) 0 (List.tabulate (#height img, fn y => y))
      fun rowSum img y = foldl (fn (x, s) => s + redAt img (x, y)) 0 (List.tabulate (#width img, fn x => x))
      val m84 = mk (8, 4)
    in
      section "lineAA";
      check "horizontal, vertical and 45-degree lines are line"
        (List.all (fn l => sameImg (wu l, plain l))
           [(3, 5, 30, 5), (30, 5, 3, 5), (7, 2, 7, 38), (2, 2, 30, 30), (30, 2, 2, 30), (9, 9, 9, 9),
            (~10, 4, 60, 4), (5, ~20, 5, 80), (~7, ~7, 50, 50)]);
      let val img = wu (1, 1, 34, 12)
      in
        check "each column of a shallow line has a coverage of 255"
          (List.all (fn x => colSum img x = 255) (List.tabulate (34, fn i => i + 1)));
        check "and nothing outside its columns" (colSum img 0 = 0 andalso colSum img 35 = 0);
        checkIntList "the ends are fully covered" ([255, 255], [redAt img (1, 1), redAt img (34, 12)]);
        check "at most two pixels per column, next to each other"
          (List.all (fn x =>
               let val ys = List.filter (fn y => redAt img (x, y) > 0) (List.tabulate (41, fn y => y))
               in case ys of [_] => true | [a, b] => b = a + 1 | _ => false end)
             (List.tabulate (34, fn i => i + 1)));
        check "the split follows the line: coverage is the distance to the other pixel"
          (* at x = 1 + 3 the line is at y = 1 + 3 * 11 / 33 = 2 exactly; at x = 1 + 4 it is
             a third of the way from row 2 to row 3 *)
          ([redAt img (4, 2), redAt img (5, 2), redAt img (5, 3)] = [255, 170, 85])
      end;
      let val img = wu (30, 2, 22, 39)
      in
        check "each row of a steep line has a coverage of 255"
          (List.all (fn y => rowSum img y = 255) (List.tabulate (38, fn i => i + 2)));
        check "and nothing outside its rows" (rowSum img 1 = 0 andalso rowSum img 40 = 0)
      end;
      check "swapping the endpoints gives the same pixels"
        (List.all (fn (x0, y0, x1, y1) => sameImg (wu (x0, y0, x1, y1), wu (x1, y1, x0, y0)))
           [(1, 1, 34, 12), (30, 2, 22, 39), (3, 30, 38, 4), (~5, 9, 50, 13), (12, ~8, 17, 60)]);
      check "a clipped line keeps its pixels"
        (List.all (fn (x0, y0, x1, y1) =>
             let val wholeLine = R.lineAA (R.blank (60, 60) black)
                                   { x0 = x0 + 20, y0 = y0 + 20, x1 = x1 + 20, y1 = y1 + 20 } white
             in sameImg (R.lineAA (R.blank (20, 20) black) { x0 = x0, y0 = y0, x1 = x1, y1 = y1 } white,
                         R.crop wholeLine { x = 20, y = 20, w = 20, h = 20 })
             end)
           [(~20, ~7, 39, 31), (~20, 31, 39, ~7), (~3, ~20, 14, 39), (14, ~20, ~3, 39),
            (~20, 5, 39, 6), (5, 39, 6, ~20), (~20, ~20, 39, 39), (~20, 30, 5, 39)]);
      checkIntList "a line across the whole int range" ([4, 255, 255],
        let val img = R.lineAA (R.blank (8, 4) black) { x0 = minI, y0 = minI, x1 = maxI, y1 = maxI } white
        in [countWhere img (fn p => redAt img p > 0), redAt img (0, 0), redAt img (3, 3)] end);
      checkInt "a line wholly off the canvas draws nothing"
        (0, countLit (R.lineAA m84 { x0 = minI, y0 = 9, x1 = maxI, y1 = 20 } red));
      checkPixel "a translucent color is scaled by coverage"
        (R.lineAA dark { x0 = 1, y0 = 1, x1 = 34, y1 = 12 } half) (1, 1) grey;
      checkPixel "on a transparent image coverage becomes alpha"
        (R.lineAA (mk (41, 41)) { x0 = 1, y0 = 1, x1 = 34, y1 = 12 } red) (5, 3) (rgba (255, 0, 0, 85));
      check "it blends in Src mode and ignores Over's once-per-shape rule between calls"
        (let val twice = R.withCanvas dark (fn c =>
               (C.lineAA c { x0 = 3, y0 = 5, x1 = 30, y1 = 5 } half;
                C.lineAA c { x0 = 3, y0 = 5, x1 = 30, y1 = 5 } half))
         in eqPx (I.getPixel twice (10, 5), rgba (192, 192, 192, 255)) end);

      section "circleAA";
      let
        val r = 17 and cx = 20 and cy = 20
        val img = R.circleAA dark { cx = cx, cy = cy, r = r } white
        fun dist (x, y) = Math.sqrt (real ((x - cx) * (x - cx) + (y - cy) * (y - cy)))
      in
        check "has eightfold symmetry"
          (everywhere img (fn (x, y) =>
             redAt img (x, y) = redAt img (y, x) andalso redAt img (x, y) = redAt img (40 - x, y)
             andalso redAt img (x, y) = redAt img (x, 40 - y)));
        checkIntList "the four axis points are fully covered" ([255, 255, 255, 255],
          map (redAt img) [(cx + r, cy), (cx - r, cy), (cx, cy + r), (cx, cy - r)]);
        check "every touched pixel is within one pixel of the circle"
          (everywhere img (fn p => redAt img p = 0 orelse Real.abs (dist p - real r) < 1.0));
        check "near the top each column carries a coverage of 255"
          (List.all (fn dx =>
               foldl (fn (y, s) => s + redAt img (cx + dx, y)) 0 (List.tabulate (cy, fn y => y)) = 255)
             (List.tabulate (17, fn i => i - 8)));
        check "near the side each row carries a coverage of 255"
          (List.all (fn dy =>
               foldl (fn (x, s) => s + redAt img (x, cy + dy)) 0 (List.tabulate (cx, fn x => x)) = 255)
             (List.tabulate (17, fn i => i - 8)));
        check "the outline is closed: every column and row it spans is touched on both sides"
          (List.all (fn d =>
               List.exists (fn y => redAt img (cx + d, y) > 0) (List.tabulate (cy + 1, fn y => y))
               andalso List.exists (fn y => redAt img (cx + d, y) > 0) (List.tabulate (cy + 1, fn y => y + cy))
               andalso List.exists (fn x => redAt img (x, cy + d) > 0) (List.tabulate (cx + 1, fn x => x))
               andalso List.exists (fn x => redAt img (x, cy + d) > 0) (List.tabulate (cx + 1, fn x => x + cx)))
             (List.tabulate (2 * r + 1, fn i => i - r)));
        check "the center stays empty" (redAt img (cx, cy) = 0);
        check "its total coverage is close to that of the plain circle"
          (let val thin = countLit (R.circle (mk (41, 41)) { cx = cx, cy = cy, r = r } red)
           in abs (sumRed img div 255 - thin) <= thin div 10 end)
      end;
      check "r = 0 is one fully covered pixel"
        (sameImg (R.circleAA dark { cx = 5, cy = 6, r = 0 } white, R.setPixel dark (5, 6) white));
      check "r < 0 draws nothing" (sameImg (R.circleAA dark { cx = 5, cy = 6, r = ~1 } white, dark));
      check "off the canvas draws nothing"
        (sameImg (R.circleAA dark { cx = ~30, cy = 6, r = 9 } white, dark)
         andalso sameImg (R.circleAA dark { cx = maxI, cy = maxI, r = 1000 } white, dark));
      check "a circle around the canvas draws nothing"
        (sameImg (R.circleAA dark { cx = 20, cy = 20, r = 100 } white, dark));
      checkIntList "a huge circle that just reaches the canvas" ([255, 0],
        let val img = R.circleAA (R.blank (8, 4) black) { cx = ~999996, cy = 2, r = 1000000 } white
        in [redAt img (4, 2), redAt img (6, 2)] end);
      check "radii up to the int limit do not raise"
        (quiet (fn () => R.circleAA dark { cx = 0, cy = 0, r = maxI } white)
         andalso quiet (fn () => R.circleAA dark { cx = minI, cy = maxI, r = maxI } white)
         andalso quiet (fn () => R.ellipseAA dark { cx = 5, cy = 5, rx = maxI, ry = 1 } white));
      checkPixel "a translucent color is scaled by coverage"
        (R.circleAA dark { cx = 20, cy = 20, r = 17 } half) (37, 20) grey;

      section "ellipseAA";
      let
        val e = { cx = 20, cy = 20, rx = 18, ry = 7 }
        val img = R.ellipseAA dark e white
        val tall = R.ellipseAA dark { cx = 20, cy = 20, rx = 7, ry = 18 } white
      in
        check "with equal radii it is circleAA"
          (List.all (fn r => sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = r, ry = r } white,
                                      R.circleAA dark { cx = 20, cy = 20, r = r } white))
             [0, 1, 2, 3, 8, 17, 25]);
        check "is symmetric about both axes"
          (everywhere img (fn (x, y) => redAt img (x, y) = redAt img (40 - x, y)
                                        andalso redAt img (x, y) = redAt img (x, 40 - y)));
        checkIntList "the four extremes are fully covered" ([255, 255, 255, 255],
          map (redAt img) [(38, 20), (2, 20), (20, 27), (20, 13)]);
        check "swapping the radii transposes the picture"
          (everywhere img (fn (x, y) => redAt img (x, y) = redAt tall (y, x)));
        check "stays within a pixel of its bounding box"
          (everywhere img (fn (x, y) => redAt img (x, y) = 0
                                        orelse (x >= 1 andalso x <= 39 andalso y >= 12 andalso y <= 28)));
        check "the outline is closed"
          (List.all (fn d =>
               List.exists (fn y => redAt img (20 + d, y) > 0) (List.tabulate (21, fn y => y))
               andalso List.exists (fn y => redAt img (20 + d, y) > 0) (List.tabulate (21, fn y => y + 20)))
             (List.tabulate (37, fn i => i - 18)));
        check "a flat ellipse is the plain row or column"
          (sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = 9, ry = 0 } white,
                    R.ellipse dark { cx = 20, cy = 20, rx = 9, ry = 0 } white)
           andalso sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = 0, ry = 9 } white,
                            R.ellipse dark { cx = 20, cy = 20, rx = 0, ry = 9 } white));
        check "a negative radius draws nothing"
          (sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = ~1, ry = 5 } white, dark)
           andalso sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = 5, ry = ~1 } white, dark));
        check "a partly visible ellipse is the visible part of the whole"
          (sameImg (R.ellipseAA (R.blank (20, 20) black) { cx = 0, cy = 5, rx = 18, ry = 7 } white,
                    R.crop (R.ellipseAA (R.blank (60, 60) black) { cx = 20, cy = 25, rx = 18, ry = 7 } white)
                      { x = 20, y = 20, w = 20, h = 20 }));
        check "drawn twice on one canvas it blends twice"
          (let val twice = R.withCanvas dark (fn c => (C.ellipseAA c e half; C.ellipseAA c e half))
           in eqPx (I.getPixel twice (38, 20), rgba (192, 192, 192, 255)) end)
      end
    end

  (* ==================================================================== *)
  (* After review: overlapping pieces of an anti-aliased fill are a union  *)
  (* ==================================================================== *)

  (* Coverage of each pixel by a predicate on points, from 16 x 16 samples. *)
  fun sampled (w, h) (inside : real * real -> bool) : int list =
    List.tabulate (w * h, fn i =>
      let
        val x = real (i mod w) and y = real (i div w)
        fun count (k, n) =
          if k >= 256 then n
          else count (k + 1,
                      if inside (x + (real (k mod 16) + 0.5) / 16.0,
                                 y + (real (k div 16) + 0.5) / 16.0)
                      then n + 1 else n)
      in (count (0, 0) * 255 + 128) div 256 end)

  (* Squared distance from a point to the nearest point of a polyline. *)
  fun distance2 (pts : (real * real) list) (px, py) =
    let
      fun seg ((ax, ay), (bx, by)) =
        let
          val (dx, dy) = (bx - ax, by - ay)
          val len2 = dx * dx + dy * dy
          val t = if len2 > 0.0 then ((px - ax) * dx + (py - ay) * dy) / len2 else 0.0
          val t = if t < 0.0 then 0.0 else if t > 1.0 then 1.0 else t
          val (ex, ey) = (px - (ax + t * dx), py - (ay + t * dy))
        in ex * ex + ey * ey end
      fun go (a :: (rest as b :: _), best) = go (rest, Real.min (best, seg (a, b)))
        | go ([a], best) = Real.min (best, seg (a, a))
        | go ([], best) = best
    in go (pts, 1E30) end

  fun reviewTests () =
    let
      fun soft (w, h) (width, cap, join, limit, closed) pts =
        R.strokePolyline (R.blank (w, h) black)
          { width = width, cap = cap, join = join, miterLimit = limit, closed = closed,
            antialias = true } pts white
      fun reds (img : I.image) = List.tabulate (#width img * #height img, fn i =>
        redAt img (i mod #width img, i div #width img))
      fun worst (xs, ys) = ListPair.foldl (fn (a, b, m) => Int.max (m, abs (a - b))) 0 (xs, ys)
      fun total xs = foldl (op +) 0 xs
      (* how far the pixel values may be from the 16 x 16 reference: its own
         noise, the polygons that stand in for round parts, and 16 strips *)
      val tolerance = 24
    in
      section "anti-aliased strokes: round caps and joins are not counted twice";
      let val img = soft (40, 28) (5.0, R.RoundCap, R.MiterJoin, 10.0, false) [(8.0, 10.0), (30.0, 10.0)]
      in
        (* the long sides are at y = 7.5 and 12.5; the caps lie inside them there *)
        checkIntList "round cap: the top edge is half covered from end to end"
          (List.tabulate (22, fn _ => 128), List.tabulate (22, fn i => redAt img (8 + i, 7)));
        checkIntList "round cap: so is the bottom edge"
          (List.tabulate (22, fn _ => 128), List.tabulate (22, fn i => redAt img (8 + i, 12)));
        checkIntList "round cap: the inside is fully covered"
          (List.tabulate (22, fn _ => 255), List.tabulate (22, fn i => redAt img (8 + i, 10)));
        check "round cap: the cap itself tapers off"
          (redAt img (7, 7) > 0 andalso redAt img (7, 7) < 128 andalso redAt img (5, 7) = 0
           andalso redAt img (7, 7) = redAt img (30, 7) andalso redAt img (6, 10) = 255
           andalso redAt img (5, 10) > 0 andalso redAt img (5, 10) <= 128
           andalso redAt img (5, 10) = redAt img (32, 10) andalso redAt img (4, 10) = 0);
        checkRealTol 1.3 "round cap: summed coverage is length * width + pi * (width / 2)^2"
          (22.0 * 5.0 + pi * 6.25, real (sumRed img) / 255.0)
      end;
      let val img = soft (40, 28) (5.0, R.ButtCap, R.RoundJoin, 10.0, false)
                      [(8.0, 10.0), (19.0, 10.0), (30.0, 10.5)]
      in
        checkIntList "round join on a nearly straight path: the edge before the joint stays half covered"
          ([128, 128, 128, 128], map (redAt img) [(15, 7), (16, 7), (17, 7), (18, 7)])
      end;
      app (fn (name, width, cap, join, closed, pts) =>
             let
               val img = soft (48, 28) (width, cap, join, 10.0, closed) pts
               val line = if closed then pts @ [hd pts] else pts
               val hw2 = width * width / 4.0
               val reference = sampled (48, 28) (fn p => distance2 line p <= hw2)
               val deep = (width / 2.0 - 0.75) * (width / 2.0 - 0.75)
             in
               check (name ^ ": every pixel is close to the distance reference")
                 (worst (reds img, reference) <= tolerance);
               check (name ^ ": summed coverage within 2% of the reference")
                 (abs (total (reds img) - total reference) * 50 <= total reference);
               check (name ^ ": pixels well inside are fully covered")
                 (width < 1.5 orelse
                  everywhere img (fn (x, y) =>
                    distance2 line (real x + 0.5, real y + 0.5) > deep orelse redAt img (x, y) = 255))
             end)
          [ ("wavy line, width 2.5", 2.5, R.RoundCap, R.RoundJoin, false,
             [(4.0, 14.0), (8.0, 9.5), (12.0, 7.0), (16.0, 8.0), (20.0, 12.5), (24.0, 18.0),
              (28.0, 20.5), (32.0, 20.0), (36.0, 16.0), (40.0, 11.0), (44.0, 9.0)]),
            ("wavy line, width 1", 1.0, R.RoundCap, R.RoundJoin, false,
             [(4.0, 14.0), (8.0, 9.5), (12.0, 7.0), (16.0, 8.0), (20.0, 12.5), (24.0, 18.0),
              (28.0, 20.5), (32.0, 20.0), (36.0, 16.0), (40.0, 11.0), (44.0, 9.0)]),
            ("zigzag with sharp turns, width 5", 5.0, R.RoundCap, R.RoundJoin, false,
             [(6.0, 22.0), (14.0, 5.0), (19.0, 21.5), (30.0, 6.0), (42.0, 21.0)]),
            ("path that crosses itself, width 4", 4.0, R.RoundCap, R.RoundJoin, false,
             [(5.0, 5.0), (42.0, 22.0), (42.0, 6.0), (6.0, 23.0)]),
            ("closed triangle, width 6", 6.0, R.ButtCap, R.RoundJoin, true,
             [(8.0, 22.0), (24.0, 5.0), (40.0, 21.0)]),
            ("straight line, width 3", 3.0, R.RoundCap, R.MiterJoin, false,
             [(6.0, 9.25), (41.0, 17.5)]) ];

      section "anti-aliased strokes: retraced paths";
      let
        val seg = [(8.0, 10.25), (30.0, 10.25)]
        val once = soft (40, 28) (2.0, R.ButtCap, R.MiterJoin, 10.0, false) seg
      in
        checkIntList "a butt-capped segment: a quarter, a whole and three quarters of three rows"
          ([191, 255, 64], map (fn y => redAt once (15, y)) [9, 10, 11]);
        check "a closed two-point path is the open one"
          (List.all (fn j => sameImg (soft (40, 28) (2.0, R.ButtCap, j, 10.0, true) seg, once))
             [R.MiterJoin, R.BevelJoin]);
        check "out and back is once"
          (List.all (fn j =>
               sameImg (soft (40, 28) (2.0, R.ButtCap, j, 10.0, false) (seg @ [hd seg]), once))
             [R.MiterJoin, R.BevelJoin]);
        check "out, back and out again is once"
          (sameImg (soft (40, 28) (2.0, R.ButtCap, R.BevelJoin, 10.0, false) (seg @ seg), once));
        (* the two are computed along different routes, so allow the last step *)
        check "a slanted segment retraced is the segment, to within one step"
          (List.all (fn slant =>
               worst (reds (soft (40, 28) (3.5, R.ButtCap, R.BevelJoin, 10.0, false) (slant @ [hd slant])),
                      reds (soft (40, 28) (3.5, R.ButtCap, R.BevelJoin, 10.0, false) slant)) <= 1)
             [[(5.0, 6.5), (33.0, 19.25)], [(3.0, 9.0), (37.0, 10.3)], [(20.0, 2.0), (21.5, 26.0)]]);
        check "a round-capped line retraced is the line, to within one step"
          (worst (reds (soft (40, 28) (5.0, R.RoundCap, R.RoundJoin, 10.0, false) (seg @ [hd seg])),
                  reds (soft (40, 28) (5.0, R.RoundCap, R.RoundJoin, 10.0, false) seg)) <= 1)
      end;

      section "anti-aliased strokes: the inside is exactly the color";
      let
        (* found by the review: one pixel inside this stroke came out at 254 *)
        val img = R.strokePolyline (mk (40, 10))
                    { width = 8.0, cap = R.ButtCap, join = R.MiterJoin, miterLimit = 2.0,
                      closed = false, antialias = true }
                    [(18.216052747338733, 20.258564770030866), (0.0, 15.0),
                     (17.5, 4.55702754011298), (16.0, 1.0)] white
      in
        checkIntList "no pixel of 254 where a join meets its segments"
          ([255, 255, 255, 255, 255, 255, 255],
           List.tabulate (7, fn i => Word8.toInt (#a (I.getPixel img (14 + i, 4)))))
      end;
      let
        val () = reseed 2
        fun pt () = (real (rnd 160) / 4.0 + 4.0, real (rnd 80) / 4.0 + 4.0)
        fun trial _ =
          let
            val pts = List.tabulate (3 + rnd 3, fn _ => pt ())
            val width = real (12 + rnd 20) / 4.0
            val img = R.strokePolyline (mk (48, 28))
                        { width = width, cap = R.ButtCap, join = R.RoundJoin, miterLimit = 3.0,
                          closed = true, antialias = true } pts white
            (* a pixel is inside when its center is half a diagonal (0.71)
               inside; round joins are polygons up to 0.1 short of the circle *)
            val deep = (width / 2.0 - 0.85) * (width / 2.0 - 0.85)
            val line = pts @ [hd pts]
          in
            everywhere img (fn (x, y) =>
              distance2 line (real x + 0.5, real y + 0.5) > deep
              orelse #a (I.getPixel img (x, y)) = 0w255)
          end
      in
        check "150 random closed round-joined strokes: alpha 255 wherever a pixel is well inside"
          (List.all trial (List.tabulate (150, fn i => i)))
      end;
      check "miter and bevel joins: alpha 255 wherever a pixel is well inside"
        (* a hexagon turns by 60 degrees at each corner, where a bevel still
           reaches cos 30 = 0.866 of the half-width *)
        (List.all (fn (join, width) =>
             let
               val hexagon = [(14.0, 4.5), (34.0, 4.0), (43.5, 14.0), (34.0, 24.0), (14.0, 23.5), (4.5, 14.0)]
               val img = R.strokePolyline (mk (48, 28))
                           { width = width, cap = R.ButtCap, join = join, miterLimit = 10.0,
                             closed = true, antialias = true } hexagon white
               val deep = (0.8 * width / 2.0 - 0.75) * (0.8 * width / 2.0 - 0.75)
             in
               everywhere img (fn (x, y) =>
                 distance2 (hexagon @ [hd hexagon]) (real x + 0.5, real y + 0.5) > deep
                 orelse #a (I.getPixel img (x, y)) = 0w255)
             end)
           [(R.MiterJoin, 4.0), (R.BevelJoin, 4.0), (R.MiterJoin, 6.5), (R.BevelJoin, 6.5),
            (R.MiterJoin, 9.25), (R.BevelJoin, 9.25)]);

      section "anti-aliased fillPath: overlapping contours";
      let
        val dark = R.blank (20, 20) black
        fun cov rule cs = R.fillPath dark (pathAA rule cs) white
        val a = box (2.25, 2.25, 10.25, 10.25) and b = box (6.5, 6.5, 14.5, 14.5)
        fun area img = real (sumRed img) / 255.0
      in
        (* pixel (10, 6) holds a's right edge and b's top edge: a covers its
           left quarter, b its lower half, together 1/4 + 1/2 - 1/8 *)
        checkIntList "NonZero: a pixel partly covered by both gets the area of their union"
          ([159, 255, 64, 128], map (redAt (cov R.NonZero [a, b])) [(10, 6), (8, 8), (10, 4), (12, 6)]);
        checkIntList "EvenOdd: and the area covered by exactly one"
          ([128, 0, 64, 128], map (redAt (cov R.EvenOdd [a, b])) [(10, 6), (8, 8), (10, 4), (12, 6)]);
        checkRealTol 0.5 "NonZero: summed coverage is the area of the union"
          (64.0 + 64.0 - 3.75 * 3.75, area (cov R.NonZero [a, b]));
        checkRealTol 0.5 "EvenOdd: summed coverage leaves the overlap out twice"
          (64.0 + 64.0 - 2.0 * 3.75 * 3.75, area (cov R.EvenOdd [a, b]));
        check "NonZero: the same contour twice is the contour once, to within one step"
          (sameImg (cov R.NonZero [a, a], cov R.NonZero [a])
           andalso List.all (fn c => worst (reds (cov R.NonZero [c, c]), reds (cov R.NonZero [c])) <= 1)
                     [star, [(1.0, 1.0), (17.0, 2.0), (5.0, 15.0)],
                      [(1.0, 5.0), (19.0, 5.25), (19.0, 9.0), (1.0, 8.9)]]);
        check "EvenOdd: the same contour twice is nothing"
          (List.all (fn c => sameImg (cov R.EvenOdd [c, c], dark))
             [a, star, [(1.0, 1.0), (17.0, 2.0), (5.0, 15.0)]]);
        check "NonZero: a contour and its reverse cancel"
          (sameImg (cov R.NonZero [star, rev star], dark));
        check "NonZero: a shape cut in two along an edge is the shape, to within one step"
          (worst (reds (cov R.NonZero [[(2.0, 2.0), (18.0, 3.5), (7.25, 17.0)],
                                              [(18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]]),
                         reds (cov R.NonZero [[(2.0, 2.0), (18.0, 3.5), (19.0, 18.0), (7.25, 17.0)]])) <= 1)
      end;
      let
        val () = reseed 3
        fun pt () = (real (rnd 140 - 20) / 4.0, real (rnd 140 - 20) / 4.0)
        fun contours () = List.tabulate (2 + rnd 2, fn _ => List.tabulate (3 + rnd 4, fn _ => pt ()))
        val cases = List.tabulate (25, fn _ => contours ())
        fun agree rule = List.all (fn cs =>
          let
            val img = R.fillPath (R.blank (30, 30) black) (pathAA rule cs) white
            val reference = sampled (30, 30) (fn p =>
              let val n = windingAt cs p
              in case rule of R.EvenOdd => n mod 2 <> 0 | R.NonZero => n <> 0 end)
          in worst (reds img, reference) <= tolerance end) cases
      in
        check "25 random overlapping paths against sampled winding numbers, NonZero" (agree R.NonZero);
        check "25 random overlapping paths against sampled winding numbers, EvenOdd" (agree R.EvenOdd)
      end;

      section "after review: bounds, limits and rounding";
      check "ellipseAA with one zero radius costs the visible run, whatever the other radius"
        (let val dark = R.blank (41, 41) black
         in sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = 0, ry = maxI } white,
                     R.line dark { x0 = 20, y0 = 0, x1 = 20, y1 = 40 } white)
            andalso sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = maxI, ry = 0 } white,
                             R.line dark { x0 = 0, y0 = 20, x1 = 40, y1 = 20 } white)
            andalso sameImg (R.circleAA dark { cx = 20, cy = minI, r = 0 } white, dark)
            andalso sameImg (R.ellipseAA dark { cx = 60, cy = 20, rx = 0, ry = maxI } white, dark)
            andalso sameImg (R.ellipseAA dark { cx = 20, cy = 20, rx = 0, ry = 0 } white,
                             R.setPixel dark (20, 20) white)
         end);
      let
        val ell = [(2.0, 3.0), (13.0, 3.0), (13.0, 14.0)]
        fun limited l = R.strokePolyline (mk (24, 20))
                          { width = 4.0, cap = R.ButtCap, join = R.MiterJoin, miterLimit = l,
                            closed = false, antialias = false } ell red
      in
        check "an infinite miter limit always miters, a NaN or small one never, the sign is ignored"
          (sameImg (limited (1.0 / 0.0), limited 100.0)
           andalso sameImg (limited (0.0 / 0.0), limited 1.0)
           andalso sameImg (limited 0.0, limited 1.0) andalso sameImg (limited ~0.9, limited 1.0)
           andalso sameImg (limited ~100.0, limited 100.0)
           andalso lit (limited (1.0 / 0.0)) (14, 1) andalso not (lit (limited (0.0 / 0.0)) (14, 1)))
      end;
      let val img = R.lineAA (R.blank (9, 5) black) { x0 = 0, y0 = 0, x1 = 7, y1 = 3 } white
      in
        (* at x = 2 the line is at y = 6/7: 255 * 6/7 = 218.57, which rounds to 219 *)
        checkIntList "lineAA: the coverage split is rounded to nearest" ([36, 219, 146, 109],
          map (redAt img) [(2, 0), (2, 1), (1, 0), (1, 1)])
      end;
      checkPixel "a translucent color under partial coverage: alpha * coverage rounded to nearest"
        (* 128 * 219 / 255 = 109.93 *)
        (R.lineAA (mk (9, 5)) { x0 = 0, y0 = 0, x1 = 7, y1 = 3 } half) (2, 1) (rgba (255, 255, 255, 110));
      let
        val quarter = { cx = 12, cy = 12, r = 8, startAngle = 0.0, endAngle = pi / 2.0 }
        val a = R.arc (mk (25, 25)) quarter red
        val p = R.pieSlice (mk (25, 25)) quarter red
      in
        check "arc: both ends of the sweep are included"
          (lit a (20, 12) andalso lit a (12, 20) andalso not (lit a (12, 4)) andalso not (lit a (4, 12)));
        check "pieSlice: both bounding radii are included"
          (List.all (fn d => lit p (12 + d, 12) andalso lit p (12, 12 + d)) [0, 1, 4, 8]
           andalso not (lit p (11, 12)) andalso not (lit p (12, 11)))
      end;
      check "thickLine: a zero-length one is a square of the width, not a row"
        (countLit (R.thickLine (mk (24, 20)) { x0 = 10, y0 = 10, x1 = 10, y1 = 10, width = 7 } red) = 49)
    end

  fun run () =
    (reset ();
     runAll ();
     goldenTests ();
     baselineTests ();
     arcTests ();
     canvasTests ();
     modeTests ();
     clipTests ();
     shapeTests ();
     pathTests ();
     coverageTests ();
     strokeTests ();
     outlineTests ();
     reviewTests ();
     Harness.run ())
end
