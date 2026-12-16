type space = { kind : Space.t; x : int; y : int; delay : bool }
type route = { name : string; piles : int; spaces : space list }

type t = {
  number : int;
  from : string;
  destination : string;
  plane : int * int;
  routes : route list;
  time_route : int;
  time_start : int;
}

let s kind x y = { kind; x; y; delay = false }

(** The last space before a delay. *)
let stop kind x y = { kind; x; y; delay = true }

let route ?(piles = 2) name spaces = { name; piles; spaces }

let stage ?(time_route = 0) number from destination ~time ~plane routes =
  { number; from; destination; plane; routes; time_route; time_start = time }

let simple spaces = [ route "" spaces ]

let sydney =
  let start =
    [
      s Storm 95 130; s Storm 105 243; s Storm 98 352; s Storm 103 475;
      s Storm 130 592; s Storm 215 512;
    ]
  in
  [
    route "A"
      (start
      @ [
          s Storm 232 412; s Storm 232 310; s Storm 330 280; s Storm 433 312;
          s Storm 455 415; s Storm 550 483;
        ]);
    route "A, Shortcut"
      (start
      @ [
          s Storm 268 600; stop (Fog 4) 370 612; s Storm 520 583;
          s Storm 550 483;
        ]);
    route "B"
      [
        s (Fog 5) 250 68; s (Fog 4) 253 180; s (Fog 6) 367 165;
        s (Fog 5) 440 82; s (Fog 5) 553 98; s (Fog 7) 518 200;
        s (Fog 5) 565 295; s (Fog 6) 650 232; s (Fog 5) 755 268;
        s (Fog 6) 722 378;
      ];
  ]

let juneau =
  let start = s Helicopter 150 413 in
  let finish = [ s Dog_sled 1795 325; s (Fog 5) 1678 332; s Storm 1565 337 ] in
  [
    route "A"
      ((start
       :: [
            s Storm 143 273; s Storm 205 157; s Storm 333 208; s Donkey 453 152;
            s Storm 590 162; s (Fog 6) 717 132; s (Fog 5) 840 112;
            s Storm 888 220; s Donkey 1137 107; s Storm 1238 167;
            s Storm 1345 102; s Storm 1440 177; s Donkey 1535 95;
            s Storm 1627 177; s (Fog 6) 1712 92; s Storm 1783 187;
          ])
      @ finish);
    route "B" ~piles:1
      [
        start; stop Ice 300 420; stop Ice 482 412; stop Ice 663 400;
        stop Ice 832 382; stop Ice 1135 367; stop Ice 1280 360;
      ];
    route "C" ~piles:3
      ((start
       :: [
            s On_foot 155 547; s Helicopter 235 650; s Helicopter 355 545;
            s Cracked_ice 467 643; s Paragliding 567 533; s Paragliding 680 622;
            s Helicopter 780 505; s Cracked_ice 882 602; s On_foot 1133 590;
            s On_foot 1235 510; s On_foot 1335 590; s Cracked_ice 1430 502;
            s On_foot 1520 572; s Cracked_ice 1610 477; s On_foot 1700 545;
            s On_foot 1775 450;
          ])
      @ finish);
  ]

let all =
  [
    stage 1 "Aachen" "Constance" ~time:2 ~plane:(377, 485)
      (simple
         [
           s Train 412 110; s Train 560 258; s Train 705 125; s Train 845 230;
           s Train 775 380; s Train 658 515; s Train 508 640;
         ]);
    stage 2 "Appenzell" "Davos" ~time:3 ~plane:(1772, 607)
      (simple
         [
           s On_foot 1722 120; s On_foot 1540 92; s On_foot 1380 208;
           s On_foot 1225 105; s On_foot 1120 240; s On_foot 1125 425;
           s On_foot 1250 540; s Train 1435 468; s On_foot 1625 508;
         ]);
    stage 3 "St. Moritz" "Milan" ~time:5 ~plane:(255, 618)
      (simple
         [
           s Skis 530 135; s Skis 403 222; s Skis 228 138; s Skis 155 275;
           stop Skis 293 348; s Scooter 577 425; s Scooter 745 415;
           s Scooter 812 565; s Scooter 633 600; s Scooter 455 600;
         ]);
    stage 4 "Verona" "Venice" ~time:7 ~plane:(1632, 665)
      (simple
         [
           s Scooter 1340 130; s Scooter 1512 130; s Scooter 1698 168;
           s Scooter 1775 320; s Scooter 1612 402; s Scooter 1455 355;
           s Scooter 1292 328; s Bicycle 1130 368; s Bicycle 1070 510;
           s Bicycle 1185 615; s Bicycle 1322 570; s Bicycle 1480 560;
         ]);
    stage 6 "Rome" "Athens" ~time:6 ~plane:(1720, 487)
      (simple
         [
           s Bicycle 1307 130; s Bicycle 1485 102; s Bicycle 1645 142;
           s Bicycle 1565 280; s Bicycle 1400 342; s Bicycle 1210 295;
           s (Fog 6) 1063 378; stop (Fog 7) 1060 555; s Helicopter 1267 567;
           s Helicopter 1415 535; s Helicopter 1570 570;
         ]);
    stage 7 "Piraeus" "Alexandria" ~time:6 ~plane:(257, 513)
      (simple
         [
           s (Fog 7) 615 75; s (Fog 6) 455 75; s (Fog 7) 298 95;
           s (Fog 6) 190 203; s (Fog 5) 253 342; s (Fog 7) 420 328;
           stop Storm 540 243; s Storm 812 265; s Storm 778 450;
           s Storm 645 555; s Storm 470 508;
         ]);
    stage 9 "Cairo" "Riyadh" ~time:5 ~plane:(703, 347)
      (simple
         [
           s Donkey 175 170; s Donkey 290 88; s Donkey 447 78; s Donkey 605 93;
           s Donkey 570 240; s Helicopter 427 267; s Donkey 285 300;
           s Donkey 213 437; s Donkey 310 570; s Donkey 450 542;
           s Donkey 543 418;
         ]);
    stage 10 "Jim Corbett National Park" "Delhi" ~time:7 ~plane:(1115, 95)
      (simple
         [
           s Jeep 1733 543; s Jeep 1717 380; s Jeep 1740 207; s Jeep 1580 100;
           s Jeep 1432 175; s Jeep 1478 330; s Jeep 1490 497; s Jeep 1365 617;
           stop Machetes 1200 652; s Machetes 983 508; s Machetes 990 365;
           s Machetes 1148 310; s Machetes 1265 195;
         ]);
    stage 12 "Himalayas" "Kathmandu" ~time:10 ~plane:(1050, 558)
      (simple
         [
           s Dog_sled 1368 370; s Dog_sled 1225 398; s Dog_sled 1075 367;
           s Dog_sled 1050 225; s Dog_sled 1103 100; s Skis 1258 100;
           s Skis 1393 135; s Helicopter 1540 162; s Donkey 1677 107;
           s Helicopter 1760 222; s Helicopter 1757 362; s Helicopter 1692 500;
           s Helicopter 1680 650; s Helicopter 1520 567; s Dog_sled 1378 640;
           s Dog_sled 1218 603;
         ]);
    stage 13 "Chandragiri Hill" "Lhasa" ~time:8 ~plane:(557, 390)
      (simple
         [
           s Cable_car 115 217; s Cable_car 245 275; s Cable_car 183 393;
           s Cable_car 130 508; s Paragliding 230 600; s Helicopter 358 575;
           s Paragliding 410 455; s Paragliding 365 325; s Paragliding 348 180;
           s Paragliding 483 112; s Paragliding 643 108; s Paragliding 745 215;
           s Paragliding 725 360;
         ]);
    stage 15 "Sydney" "Buenos Aires" ~time_route:2 ~time:6 ~plane:(678, 487)
      sydney;
    stage 17 "Sugarloaf" "Rio de Janeiro" ~time:9 ~plane:(713, 448)
      (simple
         [
           s Cable_car 323 325; s Cable_car 443 270; s Cable_car 552 350;
           s Cable_car 548 482; s Cable_car 448 577; s Cable_car 305 570;
           s Cable_car 163 522; s Bicycle 138 380; s Bicycle 137 243;
           s Helicopter 205 133; s Helicopter 343 143; s Helicopter 488 138;
           s Helicopter 637 153; s Helicopter 697 292;
         ]);
    stage 18 "Brazilian Rainforest" "Brazilian Rainforest" ~time:9 ~plane:(1355, 557)
      (simple
         [
           s Jeep 1378 310; s Jeep 1215 278; s Jeep 1143 390; stop Jeep 1197 517;
           s Machetes 1020 607; s Donkey 1017 442; s Machetes 1027 290;
           s Paragliding 1020 133; s Machetes 1168 140; s Paragliding 1347 140;
           s Machetes 1547 130; s Donkey 1715 133; s Machetes 1742 267;
           s Paragliding 1617 397; s Machetes 1740 497; s Paragliding 1660 623;
           s Machetes 1508 587;
         ]);
    stage 21 "Juneau" "Dawson City" ~time:12 ~plane:(1437, 350) juneau;
    stage 22 "Kulusuk" "Tasiilaq" ~time:8 ~plane:(663, 487)
      (simple
         [
           s Dog_sled 155 370; s Ice 150 225; s Ice 255 115; s Cracked_ice 425 108;
           s Skis 590 110; s Ice 745 120; s Cracked_ice 853 208; s Skis 835 342;
           s Ice 672 322; s Cracked_ice 523 283; s Skis 378 318;
           s Dog_sled 308 450; s Cracked_ice 375 585; s Ice 535 577;
         ]);
    stage 24 "Inverness" "Paris" ~time:2 ~plane:(825, 595)
      (simple
         [
           stop Scooter 448 95; s Paragliding 272 175; s Paragliding 147 237;
           stop Paragliding 140 380; stop (Fog 5) 130 572; stop Storm 293 610;
           stop Helicopter 312 425; stop Skis 435 283; s Cable_car 583 190;
           stop Cable_car 690 103; stop Dog_sled 850 130; s Bicycle 760 287;
           stop Bicycle 627 320; stop Machetes 478 447; stop Jeep 562 607;
           stop Helicopter 692 445;
         ]);
  ]

let find number = List.find_opt (fun stage -> stage.number = number) all
let last_stage = 25

let rounds stage =
  List.length (List.nth stage.routes stage.time_route).spaces - stage.time_start
