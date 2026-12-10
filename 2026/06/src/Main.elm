module Main exposing (..)

{- Advent of Code 2026. Day 06: Obscured Airfield. -}

import Browser 
import Html exposing (Html)
import Html.Attributes
import Html.Events exposing (onClick)
import Dict exposing (Dict)
import Set exposing (Set)
import Svg exposing (Svg)
import Svg.Attributes exposing (..)
import Time

defaultUntangleTickInterval : Float
defaultUntangleTickInterval = 5

defaultAlignTickInterval : Float
defaultAlignTickInterval = 3000

alignmentPosLight1 = (47, 30)
alignmentPosLight2 = (29, 59)
alignmentPosLight3 = (56, 35)

-- MAIN

main =
  Browser.element
    { init = init
    , view = view
    , update = update
    , subscriptions = subscriptions }

-- MODEL

type DataSource = Input | Sample

type alias LightId = Int 

type alias Square = List LightId

type alias Pos = (Int, Int)

type alias Model = 
  { dataSource : DataSource
  , lookup : Dict LightId (Set LightId)
  , topCorner : Pos 
  , position : Pos 
  , delta : Pos 
  , dim : Int 
  , currentSquare : Square
  , remainingSquares : List Square
  , grid : Dict Pos LightId
  , transformations : (Int, Bool)
  , middleLight : Maybe LightId
  , position2026 : Maybe Pos 
  , untangling : Bool 
  , untangled : Bool 
  , aligning : Bool 
  , aligned : Bool 
  , offset : Pos
  , paused : Bool 
  , tickInterval : Float 
  , debug : String }

sample0 : String
sample0 = """7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"""

sample : String 
sample = """1-2,6
2-1,3,7
3-2,4,8
4-3,5,9
5-4,10
6-1,7,11
7-2,6,8,12
8-3,7,9,13
9-4,8,10,14
10-5,9,15
11-6,12,16
12-7,11,13,17
13-8,12,14,18
14-9,13,15,19
15-10,14,20
16-11,17,21
17-12,16,18,22
18-13,17,19,23
19-14,18,20,24
20-15,19,25
21-16,22
22-17,21,23
23-18,22,24
24-19,23,25
25-20,24"""

input : String
input = """78-417,427
821-1308
1013-249
1344-1237,724,868
1579-949,1527,359
396-576,88
1099-78,507,25
1180-480,85
1655-1315
1141-1412,1589,1298
932-1530
1475-1038,810
822-153
1220-1419
731-622,1496,1534
738-1366
76-497,270
898-421,1531
205-317,1292,1408
637-498,1492
1431-428,1616,1342,1612
896-702
1118-113
616-9,737,760
1153-1306
334-196,1098,853
1032-881,1196,287
67-1629,27,791
828-1003
1071-274,328,626
132-493,141,1601
1541-559,756,809
1571-1230
1661-1235,567
83-136,969,316
73-1320,694
1101-1165,475
1437-1023,1008
995-893,575
683-528
1352-1647,948,98,968
1481-14
689-1186,1207,940
470-1214,1568
1216-104,693,299
45-263,1470
1558-73
34-273,271,451,1679
1123-1480,1142
182-625,1252,385
391-361,1469,849
479-499,1001,1075
834-1364,1387
63-1117,752,214
532-1297,92,505
624-1401,22
805-675,1119,1098
1636-49,658
1464-1293
155-1335,1526,1414,61
397-1533,621,1461
152-438,1557
803-762
384-382,169,525
224-253,794
944-384,1561,1670
90-1040,655
120-282,1127
1036-886
550-994
147-550,792
454-1456,1373,471
1107-1515,926,1609,565
542-1277
1334-349
338-1316,257
322-21
620-548
1631-1624,95
742-1640,1262,131
652-1043,488
1035-1482,1235,309
1207-426
1225-292,377
254-213,615,1138
1346-74
814-654
808-734,850,486
347-1030,941
377-449
1332-366
438-703
275-847,767,569
957-1545,818
1002-1564,915,415
887-325,1680
240-530
911-1174
1060-1175,1306
1017-932,906
1045-396,1392,1474
81-1589,556,447
1421-350,225
440-864
645-623,131,1100,1640
343-1313,76
1376-1125,903,898
524-690,970
1169-572,43
446-1273,230
117-220
247-1132,343
482-1008,300,575
346-110,1590
332-546,96,548,863
1015-1336,327
981-1295,1651
1476-62,657,1473
1122-1538,1380
907-5,532
1025-973,1148,53
1442-718,867
207-861,100,640
1575-894,1485,1452
1151-1051,873,407,747
1605-1378,1346
1390-1516,167,372
1065-1,1454
1203-482,995
780-1647
217-602,187
1487-658,541
1230-516,1531
1034-1114
222-98,564,1301
670-1083
897-907,2
1259-753
515-1266,612
663-208,981
833-1399,915,453
523-698,749,1135
618-1157,1511,1434,426
1128-938,656
1480-1362,1168
1492-998
891-1422,802,412,924
1557-1486
201-536,1219
97-1127
241-375,1117
849-291
599-814,447,556
238-89,1381
22-1282,1077
1517-265,227
1149-1649
378-296,1418,1472
315-1469,467
393-1109,1463,760
452-1379
245-977
223-77,647,145
363-537
721-333,766
1378-648,1131
1253-246
875-281,865,1570,1602
149-449
795-1014
226-185,3
451-861
392-1386,838,203,1546
1001-134,1044
1292-13
112-551,1316
720-173
360-1649,1546,838
850-782
500-969,1171
1255-1494
1247-234,1514
64-783
1394-1190,88,1063
1539-333,886,39
1561-1617,731
288-1099,1593
518-30,1665,1441
136-1027,1618
1274-657,1158,405
613-863
1666-857,1467,471
1650-367,1092,1429
1304-1108
989-1375
1384-1311
1174-586
505-65,1126
204-473,817,184,1331
546-318,620
1010-1333
25-902
570-1580,1677
1657-1419
12-1034,286,776
787-141,625
1478-1370,9,627
441-853
579-638,765
1012-1332,517
941-1594
804-1607
1052-602,1524
1244-146,578,710
35-1614
718-15,1169
1050-1409,1582,1173,1058
1538-1646
726-213,403,965
1600-386,1003
648-305,269,490
387-94,619
1254-660
170-423,614
29-1336,1628,597
1581-335,10
301-1156,477
840-779,662,1170,195
109-40,1363,955
1369-1345,1060
216-974,73
250-443,922
1119-661
1238-1226
1284-259,216,694
1372-752,445,419
335-1458,356
1526-1104,494
1355-1424
1111-1287,629,1229
1268-114,1144,929
1196-1449,707
1413-126
567-1417,440
1189-284,1480
158-1506,1623,725
165-140,315,815,540
1210-534,113,1191
481-946,663
23-459,71,801
626-1058
783-715
370-650,1533
138-749,1059,653
308-381,368,1067,832
1405-1675,1579
1610-686,933
408-1094,218
400-584
1548-1483
1466-30
928-492
603-215,485
561-435
1357-980,529,480
466-512,511,859,757
1051-1187,1620
778-582,1497,303
933-1298,813
348-144,1285,520
355-269,971,490,531
530-1358
581-274,1634
1340-999,1420,1004
684-1406
1562-1134,1510
1430-159,1678
1102-445,209,554
1222-38
512-1379,331
312-738
649-414,1327,428
1525-1515,953,565
682-486,220,1139
687-364,1377
1131-305,104
766-1455
364-942
1221-772,810
845-1007,841
655-1247,1433
443-1604,118
1370-1606,795
1155-488,1258,792,1451
418-290
580-1156,1340
468-1152,1121,781,112
864-197
1532-879,544
1611-1626,1488,74
751-184,1657
9-1567,1606
58-572
362-446,1343
351-64,76
107-1118,1402
668-1018,531,313
1048-1302,132
1542-605,1184,241
1524-857,1627
60-897,101,1356
37-1538,475
386-358,509
490-921
1266-573
593-1535,827,1295,1425
1173-1491,274
1276-1266
1365-720,1310
1331-1126,987
1161-621,1327,1231
212-1458,388
465-980
640-767,874
876-1344,467
826-175,777,329
1055-639,1019,1100
1438-1423,3,1183
1418-218,33,1554
265-711
577-956,72
744-1013
1396-1117,188
1591-524,1441
1047-652,1122,161
747-963
984-1292
657-1204
659-412,1422
198-225,344,464,350
373-1649
846-943,1056,1189
634-709,1124,659
1593-1566,47,1462
115-983,977
344-48,547,528
839-574,1545
5-82
672-100
697-491,1267,263
1241-1428,434,1529,1605
1157-1454,1186
948-1564,415
353-1214,192
790-296,660,168,408
1239-1575
1531-903
1144-31,730
1148-492
925-1195
986-782,1465
1505-1120,1392
1251-1298,704,556
758-1370,240
777-1042
960-1669,824
520-630,620
274-1058
931-725,1114
863-318
1112-1559,617
337-167,1511
596-237,562,869
273-929
106-1091,431
69-747,722,1460
256-766,429,39,333
191-970,1092,706
203-753,188
1323-1146,16,1516
701-646,1578,895,1675
38-1563,1021,1622
210-262,1601
1288-80,1429,1355,346
1172-81,1513
1441-883
403-565
1056-1294
1076-69,1009,963
595-1239,1095,560
1295-235,401
1635-935,690
1503-486,850
832-1653,39
908-398,916,1391
1330-1500,1283,192
1303-387,1164
728-812,201
464-700,410
161-1043,651
1145-137,304
1363-657
1404-1537,798
511-1177,35
601-548,769,50
983-566,1505,245
341-46,780,851
754-964,844
1504-1331,297
125-8,863,160
521-1116
660-1108
333-1633
1604-1491,610
111-1314,655,252
172-1507
545-1375,1136,202
806-1195,1467
1088-793
704-511
267-956,364,1011
1073-549,156
1429-244
233-1518,835,937
549-1276
1139-1140
1089-972,217,1467
1577-210,811,1022
1584-799,984
1215-1621,913
824-874,992
1580-407,747,722
219-758,514,795
1300-1505,1045,664
531-745
1028-1560,968
127-1169,144,1285,58
1486-462,437
1552-17,320
878-842
1041-453,472
1291-1164,1257,526
583-1012,991
139-687,62,942
303-695
679-373,1149,1271
1510-1348
1576-1057,925
104-1233
1455-429
881-707
970-27
197-1569
856-106,322,945
1567-737
1310-527,685
184-667,763
248-483
1626-789,834
921-1070
1231-1645
1462-420,843
709-2026,1612,1342
206-671,723,1305,37
1005-1560,212
266-996,793,676
647-215
134-1075,1226
922-1173,581
412-900,1124
33-123,208
1617-265,1670
1381-129,436
1097-1280,861,918
1402-1000,1394
1423-1350,226,759
395-597,289
1484-1360
1439-370,166,119
1627-1199,975
1527-1457
1193-1475,435,1221
154-60,488,1258
1596-1097,451,31
143-822,1
259-351,783,819
145-909,485
298-1183,75
1547-1254
956-636
1572-1320
574-448,713
1500-928
745-313,1036,1244
1540-1548,1339,257
1506-1405,1391,359
1327-955
1530-137,158,1391
852-524,191,880,1635
199-1046,1007,372
114-730
1256-671,1324
1615-130,1253
424-664
1167-1676,766,276
923-250,1243,1278
456-1493,626
554-116
568-853,361
1074-1180,544
1333-1224,614
817-667,987
519-1599,780,1393
669-1354,409,978,1149
1634-1468,775
1086-1200,1321,1319
1027-438,255
269-172
1022-1379
741-569,1072
126-1229,629
539-1643,664,1249
128-42,686,933
1317-902,1654
1265-1135,749,1154,1222
946-1176
909-1498,1674
458-109,1327,428
1406-1083,1179,299
157-263
919-16
1170-1349,150,1127
1095-997,570
719-296,660,1304
474-1529,1428,594
1236-139,261,1476
974-715,666
621-1645,1188
1187-1010,407
638-1182
517-991
483-1205,1181
1460-1009,941
361-441
1326-61,1398,718
1272-761,148,197
1473-442,1279,1274
1679-103
1660-635,86,537,1549
1042-859,732
101-2,1380
1654-25,24,1160
499-1448,1565
597-1338,1464
425-1080,1306,1369,1319
871-786
1020-811,1302
1113-1367,170,1484
93-1509,952,1297,251
1218-285,624,1077,244
654-676,72
498-53
449-1163
1146-1072,569
694-819,307
835-828,1600
110-1355
1400-1679,451,672
759-75
1639-1354,1199,978
678-1384,1559
96-613
642-1650,1364,1629
1039-561,1240,105,79
368-294
294-1551,639
1154-138,802
1126-92,87
1219-969,258,1171
310-238,214
879-841,1046,1007
1560-1446
433-1528,914,1231
1135-416
969-728
1293-1408,1015,1309
748-1489,295,1009
1212-113,927,107
1168-846
164-47,25,288
234-1433,1571
1450-1494,22
1083-1168
242-1437,1481,1453
841-75
1434-337,1454
236-1307,828,1167
86-962,1570
1166-930,927
820-1312,1527,1057,1447
739-289
998-1524
118-388,610
873-1620
1227-1318,871,21,1644
690-1665
1308-1502,389
732-1610,1177
943-711,394
543-304,166,436
175-1556
257-112,1680
462-985,720,665
773-503,44,80,346
1315-489,1098
784-1257,249
967-870,64,1459
991-1539
208-1425
612-219,1276
43-144,15
537-881
84-1253,268
1512-226,71
628-436
1598-457,1667,440
1014-612
10-854
491-1546,190
225-410
506-1375,959,353
937-807,304
1633-432,484,991
575-555,465
1389-770,1207
889-393,17
703-478,1557
190-1271,373
270-1407,864,247
1566-1282,1255
1341-1495
32-979,677
1474-576,664,1643
938-1234
905-827,1535
914-1412
867-15,1245,1033
901-934,960
691-582,905,1497
746-951,343
623-1030,181
1246-487,413,1292,317
1665-1591
16-845,1143
4-1670,59,1490
693-1131,591,1605
1490-169,944
444-533,1536
924-653,900,1154
1252-872,1399
1625-869,862,151
980-632
1519-234,1230
1364-789
656-1208,613,735
548-717
1264-849
982-10
1501-1261,135
1680-1548
1188-1461,42
1356-92,1258,907
604-811,926,7
1026-97,779
1133-187,1312
798-1106
283-858,1652,293
285-976,834
1162-397,1296,649,1161
1297-5,65
1351-463,11
752-310
416-1317,1222
1516-845
321-771,1639,116,142
658-1318,871
776-1221,435
61-1270
1659-1590,110
307-1320
791-970,1092,642
1217-495,517,1036
289-1464
339-552,189,1419
1307-680,224,276
962-278,803,635
1597-152,1049
431-1680,338
1261-199,176
685-671,1324,1101
302-391,291
1115-424
228-1441,30,1608
644-1273,193
605-904,51
1529-1346,882
997-1239,1055
399-614,1328
44-324,550
57-638,395
108-463,404,1249
494-1335,995,1602
504-227,943,1056,1334
1458-1301,564
1445-814,35,171,676
1279-62,535
54-666,1547,216,1558
1612-40,458
299-829
1408-13,327
1160-651,788,1477
762-1475,55
264-577,1581
448-1415,1663
477-580,689
200-1075
1549-1035,363
734-1029
1290-1122,652,154,101
812-83,1618
309-363,1661
1110-59,265
476-932,122,906
478-665
1649-1354
1640-1026
1534-1617,711
837-768,741,167
371-637,99
1181-555
800-1463,737,760
1559-542
1287-1138
902-78
527-896,1223
1613-149
815-480,1062,1411
1087-45,1085
1228-1271,1267,225
1321-1643
813-914,42,1141
1407-497,197
590-992,569,874
680-1553,828
1140-390
331-777,859,175
52-542,909,1112
336-410,679
692-31,1129
1116-1481
1064-836,1494
1006-616,1478,444
551-1540,1152,1484
98-415,854
757-35
320-1433,90
287-295,537
507-427,990
1676-1541,1455
68-754,904
893-1602
130-1531,1571,84
1416-498,1613,1025,20
1675-949,931
485-647,1674
144-630
1489-1667
1373-1568
1043-836
235-643
578-531,269
1395-729,1384,727
11-1321
196-805,1237
1388-967,799
563-1207,940,1286
1647-46
1182-481,243
1152-1113
277-1242,763,1555
929-271
681-307,819,716
237-292,377
866-579,461,18
1670-1110
774-1604,1582,1520
105-1181,1499,608
725-1034,1405
939-723,1305,111
1446-1673
1186-426,301
1108-1547
359-911,743
1589-1251
148-1407
1663-303,1497
297-1550,1096
1564-200,831
271-1596,1144
608-483
1594-1573,1030,1449
174-1598,1489
641-525,169
966-1146,275,306
1134-1319
1415-905,713,1497
961-885
352-1106,340,1430
1004-117,682,1140
230-998,637
770-768,1669,824
1544-41,478
401-1651
1366-262,1601
1294-1334
176-1074,1046,85
467-441,1237
74-585,882
342-385,1153,1510
788-1646,1093
1194-566,1115,245
978-644,600
510-940,477
769-674
1281-1279
823-292,1436,600
1515-755
1677-407,595
1335-1203,1270
513-229,736,1437
1652-110,1471
345-954,319
1338-1359,57
1245-522
1278-1634,502,922
1353-33,1535,1425
715-1284
894-1551,639,997
1070-420,843
1305-252,1256
1105-433,1204,1363
1342-961,1275
1232-77,541,647
420-733,1382
102-1176,1368
56-1414,1603,61
27-1591
636-264,335
735-96
279-856,21
1347-833,1238,1002,200
442-535,1158
24-164,651,1147
848-1079,1452,829
877-1085,329,1259
94-116
1262-1026
712-307,1572
261-1513
1522-851,1587
1209-1096,994,189,1659
975-387,1052
1040-1552,1206,1630
1021-416,902
675-724
973-1586
749-702
1062-315,876
730-692
1092-1424
493-811,210
1454-135
489-32,568,334
775-255
807-650,1439,543
1324-1365
1574-1285,58,380
255-1468,703
326-681,1620,712
534-842,115
1565-1175,1001
429-1066,832
1678-692,1280
1536-319,952,251
945-887,431
423-1152
1063-396,1562
1619-986
1662-211
1637-1079,399,1668
495-1012
163-1133,1164,586
562-1625,1069
484-583,961
1120-1118,1210,115
221-183,436,238
1137-953,1413,1421,1260
872-625,1041,738
382-1561,622
666-1254,1628
40-634
1190-787
1668-299,684
327-1388
379-980,248
1175-1044
785-525,382,598,1112
1592-1258,87,792,92
830-639,368
1582-1281,1491
802-1563,1222
381-294,710
461-1521,330
3-1621,1631
598-1384,622,1559
1614-704,556,814
977-797
958-1538,788,1165
1609-1020,403,1166
1447-1133,586,743
1553-835
860-506,989,95,1215
764-1417,1574
602-1467,857
123-218
389-1136,913
369-404
80-244
394-1189,1534
1114-776
1318-1472
1359-29,408
619-217,1052
70-765,28,739
927-965,403
772-12
836-488
402-86,1482,1104,1549
1664-1003,809,236,1676
1349-772,195,810
166-1381
722-941
990-1018,1070,971
153-1
765-18,186
1177-859,1672
1483-1572,1339
1385-589,1620,712
1528-1412,261
1632-1560,239,1522,1673
1096-1657,473
1098-584
1192-268,320,17
779-559,1127
187-972,950
857-1492
1130-714,740,1266,36
750-1138,842
390-822
1653-1066,368
1316-727
988-706,858,1355,1652
825-1076,951,748
727-678,917
1090-1374,630,633,43
1184-1042
796-246,1109
188-63,1372
1379-757
1469-441
1077-80
1205-379,465
1586-99,470
409-699,600,1583
162-1641,641
251-533,1206
882-1626
417-1021,538
1470-7,1515
1599-1448,831
934-640
786-21,223
541-778,695
1011-356,610,636
522-390,1139
1197-401,235
606-873,951,326
2-323
635-376,881
1444-1386,697,1259,1085
140-1469,849
1479-282
1362-684,1083
674-50,1272
422-1044,385,134,1153
1191-965,615,842
26-1064,1451,1450
89-214,904,129
1648-1168,1056,670
421-1125,1597,1371
1158-900
1147-47,161,1642
1163-1613,1225,362
1368-1651,1443
1270-631,1398
1309-289,884,205
1204-1236,1528
1658-885
594-1401
818-705,1198
588-674,148,1432
372-1201,337
1301-1581
1477-1317,1135,1093
1623-932,1034
1449-1460,609
954-987
1249-424
354-301,1065,153,1157
576-1200,1562
799-588
194-956,1172,364
985-173
1103-1101,1310,896
1260-1289,755,1525
49-1535,1554,691
450-479,200,831
293-365,804
365-858,935
66-1071,1544,855
1237-853
227-711
419-203,1102,838
1208-413,938
463-1321,539
1358-1341
413-1234
1198-1443,1197
951-963
761-50,764,1569
847-180,1280
276-794,721
14-736,1,1185
1106-23
1072-1516
528-126,350
290-1150
427-1018
1456-1263,1666,806
910-733,1462,1401,1566
571-1322,1588,1243
268-1571
686-51,1031
492-973
688-1552,889,1206
1673-1587
589-1572,1339,1360
286-1623,1017
1269-1249,1115
714-1555
1393-1647,948,831
55-561,1193
809-358,662
540-557,248,1411
1374-1245,734
1482-1526,1414
313-1217
28-18,418
119-1533,844
278-762,1570,865
1226-1252,385
1578-931,1240
411-1558,1547
291-646
103-273
920-1542,1117,904
1339-1484
186-739,638,395
471-371,1492
890-322,786,145
661-675,1631,1438
503-324,1450,1077
895-1264,1061
1243-502
91-1329,353,400
533-124,688
300-1453,465
1223-66,1365
1312-972,1576
426-1523
311-1514,1256,173
376-803,707
323-82,1314,939
1325-1125,947,1597
707-1479
1224-399
886-1067,517
1410-456,896
552-283,804
611-817,954,36
218-296
1322-1171,1446
72-599,587
885-1332,583
330-102,946
1214-1330
1401-1282
1472-1636,1554
996-472,1366,452
1195-32,1089
1496-394
1371-516,1486,152
244-367
1337-174,287,363
19-1187,1677,560,1333
1502-1404,459
281-1181,893
304-628
1093-523
1511-1523,837
428-253
979-1263,1315,806
1179-591,670,1216
150-810,1038,120
708-1336,1628,974,1299
1513-1589,1412
1306-1044
349-1608,227
1601-312
565-213
906-1518,386
1392-1118
558-876,1078,868
916-628,1145,744
469-586
1507-1452
1435-414,357,680,224
1185-1065,135,260
801-821,185,1215
547-1427,862,464
968-46,222
794-1616,432
1150-430,413
195-1403,673
514-1073,1276,406
350-1413
1419-1508
868-1532,298
607-1033,513,1023,1442
1277-678
1629-789
1672-1610,704,1298
87-1504
1054-1110,1517,1466,228
181-97,1640
930-1212,1402,1048
415-232
88-107,1392
952-345
8-318,1619
160-613,1128
1518-1600,122
133-11,1345,1086
1622-178,417
129-68,844
20-1148,149
677-925,568
1618-947
827-235
1165-698,1093
1386-491
1523-1389,768
1078-1074,1062,480
1426-1159,1397,546,520
1546-373
992-741
455-883,67,349
31-1280
410-1271
7-1556,1087
753-1396,1386
317-884,1150
912-617,52,1641
1616-253
1164-469
903-1615
1607-1220,339
232-982,854,915
15-1374
183-249,628,744
1348-1063,1190,1082
65-952,954
1509-5
553-181,1030
560-1224,177
566-1300,424
260-521,1481,1501
713-827
591-1346
1403-358,662
1367-1360,1010,614
1136-989
1019-374,1095
41-1223,720
404-1269
496-808,1465,782
1302-1166,493
1453-1116,1008
79-1578,435,1114
1343-498,230,1613
457-309,567,1337
918-767,207,847
662-559
1414-1235
509-1403,1017
959-1624,95,91
1007-1390
816-1488,1629,455,1334
1498-542,890
1199-142,644
1091-1277,322,1498
214-920
1059-1410
124-760,1006,889
272-611,345,1014,515
1550-87,550,792
324-147,26
1079-1224
1067-39
1457-291,949
340-919,1512,159
767-590
1038-803,282
258-1673,1322,536
1674-912
282-376
1156-153,999
1314-1630,90
1336-1464
1313-351,819
1171-1243
1554-1353
1499-561,281,865
1213-1259,1396,241,329
1311-622,1496
156-1358
1514-1519,985
950-163,619,1303
472-793,738
781-423
367-1364,285
430-70,884,418
1638-495,538,313
1606-240
414-1296,253
1242-1220,1508
325-1656,411,1548
844-166
1282-1494
1433-268
1289-1228,1421,157
870-497,148,799
650-233,1553
437-985,1519
1543-443,571,388,923
1024-982,1088,654
1200-1134,1643
1451-147,836
646-1264,949
77-1487,871
855-527,626,1410
936-1413,629,254,953
99-454,1568
121-653,1662,900,442
1432-769,280,1584
1018-1638
1361-1655,1373,1329,400
1084-1611,1648,585,1294
609-295,1009,1032
869-699,292
1603-58,380,1235
1448-450
306-919,1323,159
1132-825,746,1489
733-1428,594
1031-68,605
1391-911
1094-1338,123
131-1653,830
1234-290
1645-914,42
625-312
1569-440,1417
1129-1430,1106
1420-1248,117
529-521,632,1180
854-1301
987-505
1545-705
284-1123,729,1496
137-908,476
1286-1669,1389
1206-1509
1049-438,136,947
1573-553,1196,1479
1537-993,114
47-1255
1124-1158
1104-1602,1570
229-143,390
633-496,734
963-873
926-1020,1470
487-1208,984,735
1387-474,882
53-1586,371
538-427
1033-522,229
1121-1395,1316
965-113
356-212,118
865-55
1229-683
1082-182,342,787
305-1233,172
1646-651,1047
699-151,823
892-445,752,784
1409-535,1281
743-1174,1527
1250-826,1556,1087,877
736-242,143
501-781,6,1123,1362
627-795,444
460-302,1576,361,677
913-821,989
1398-1442,1023
1109-17
189-1657,1471
716-1313,606,746
584-1119,1655
1399-1238,1041
439-120,1479,97,553
1422-1658
1211-310,249,221,892
917-1277,338,106
706-880
740-667,763,1555
884-739
1037-1567,508,1606
698-1103
475-958,671
1495-530
1329-1568,1214
1061-557,248,608
536-1587
375-329,777,1184
1143-841,759
179-208,481,243,123
1563-366,1422
617-162,525
1100-830
1491-250
1068-84,246,1192,1109
559-1262
557-1264,140
1328-1668,170
168-1359,1254
1628-168
1461-119,754
1240-895,608
434-490,1378
432-721,1275
1383-50,1081,1285,764
582-1487,1636
146-1585,381,1551
383-369,1351,108
797-534,878
643-713,839
374-722,570,347
899-719,378,1318
1608-883,1517
587-1024,10,264
838-209
59-1466
1656-1320,1483,1558
702-1059,698
771-209,360,1354
665-1557,41
473-751,1504
1521-946,579,1182
861-672
888-1051,1360,1385,1010
673-772,509,286
1350-1143,1512,919
1267-190,157
314-1304,696,945,279
1273-1627,998
380-1417,1661
1016-1674,1641,603
316-500,1027,775
1201-1434,1261
793-453
82-897
972-925
631-1023,1203,1008
592-1022,175,512
1397-630,633,1465
544-1046,558
700-151,336,862
193-446,600
526-1013,784,469
1459-1299,783,327
1485-1585,1551,1507
405-1124,1363,40
993-730,798,1129
829-1637,104
1283-973,470,928
6-423,684,1328
1595-1232,695
1380-723,37
135-1201
971-668,921
1468-478
358-1003
447-577,194
398-911,744
406-530,758,156
705-1197,643
178-1332,495,538
1590-44
555-893,1205
1621-95,185
1069-1427,862
173-1324
239-1028,851,46
215-1595
100-934
1066-742
710-1036,1067
177-1452,1239,1079
167-1072
1248-510,580
1159-318,1465,1619
211-456,1058,1409
1202-1556,592,1577,604
75-1532
874-901
1424-1429,706
1436-362,193,1225
573-714,549
357-1553,370,1296
508-240,1495
1440-915,453,982,1088
1000-1190,1048
1471-552,1659
1411-379,1357
756-1262,1066,1455
319-1014,627
366-1622,1658
999-822,1140
1178-347,623,1019,1100
696-887,411,1108
51-732,1184
1583-1149,151,336
955-1105,1231
1138-629
572-1326,56
171-452,266,757
1508-763,751
1382-921,1428,434
1275-484,1616
280-735,984
1488-789,1294
1081-601,348,620
755-45,157
717-280,96,769
1493-1059,653,1662
116-209
1183-675,759
1299-1015,715
1425-981
976-624,594,1387
142-975,94
1644-1304,899,279
1667-247,864
883-27
1057-302,1457
1257-445,554
1630-82,1509
1671-750,1287,878
1085-263
1533-1296
1142-1121,781
585-591,670
1624-400,1119
1080-1510,1153,1134
535-1662
1377-267,610,774
220-1503
615-726,750
1233-848,1507
942-261,1172
632-300,1116
1585-172,578
880-935
243-1094,57
295-174
858-880
213-953
36-515,667
1176-1651,663
564-1028,1005
1588-1005,1446,388
676-1088
459-798,821
202-1500
723-2
328-1468,581,1544
1520-687,1281,62
1075-1238
85-521,1501
724-298,196
729-1142,1311
71-185,352
48-1427,683
516-898,437
1319-1345
497-64
262-452,1022
1463-796
231-469,1174,398,1013
768-992
994-1590,297
122-937,1145
964-1188,1031,128
1443-401
502-775,500
180-1678,966,159
252-1247,311
1642-1064,1255,1043
843-507,288
1053-1291,94,1303,554
141-1000,312
192-202,1375
1263-1655,1373
1029-486,1245,1139
13-1388,1584
2026-659,1658,961"""

add : LightId -> Set LightId -> Dict LightId (Set LightId) -> Dict LightId (Set LightId)
add source targets lookup = 
  let 
    fn maybe = 
      case maybe of 
        Just existing -> Just (Set.union existing targets)
        Nothing -> Just targets 
  in 
    Dict.update source fn lookup

toDictionaryLoop : List (LightId, Set LightId) -> Dict LightId (Set LightId) -> Dict LightId (Set LightId) 
toDictionaryLoop connList lookup = 
  case connList of 
    [] -> lookup 
    (light, cs) :: t -> 
      let 
        lightSet = Set.insert light Set.empty 
        csList = cs |> Set.toList 
        updatedLookup = List.foldl (\c m -> add c lightSet m) (add light cs lookup) csList
      in 
        toDictionaryLoop t updatedLookup 
  
toDictionary : List (LightId, Set LightId) -> Dict LightId (Set LightId)
toDictionary connList = 
  toDictionaryLoop connList Dict.empty 

parseLine : String -> (LightId, Set LightId)
parseLine s = 
  case s |> String.split "-" of 
    [ sourceStr, targetsStr ] -> 
      let 
        parseInt = String.toInt >> Maybe.withDefault 0
        sourceId = sourceStr |> parseInt
        targetIds = targetsStr |> String.split "," |> List.map parseInt |> Set.fromList
      in 
        (sourceId, targetIds)
    _ -> (0, Set.empty)

initModel : DataSource -> Model 
initModel dataSource = 
  let 
    data = 
      case dataSource of 
        Input -> input 
        Sample -> sample 
    lines = data |> String.split "\n"
    lookup = lines |> List.map parseLine |> toDictionary 
  in 
    { dataSource = dataSource
    , lookup = lookup 
    , topCorner = (0, 0)
    , position = (0, 0)
    , delta = (0, -1)
    , dim = 0
    , untangling = False
    , untangled = False
    , aligning = False 
    , aligned = False 
    , offset = (0, 0)
    , currentSquare = []
    , remainingSquares = []
    , middleLight = Nothing
    , position2026 = Nothing
    , grid = Dict.empty
    , transformations = (0, False)
    , paused = True 
    , tickInterval = defaultUntangleTickInterval 
    , debug = "?" }

init : () -> (Model, Cmd Msg)
init _ =
  (initModel Input, Cmd.none)

-- UPDATE

type Msg = 
  Tick 
  | Step 
  | TogglePlay
  | Faster 
  | Slower 
  | Clear 
  | UseInput
  | UseSample

updateClear : Model -> Model
updateClear model = 
  initModel model.dataSource

findEdges : Dict LightId (Set LightId) -> Square 
findEdges lookup = 
  lookup 
  |> Dict.toList 
  |> List.filter (\(light, conns) -> Set.size conns < 4)
  |> List.map (\(light, conns) -> light)

findCorners : Dict LightId (Set LightId) -> Square 
findCorners lookup = 
  lookup 
  |> Dict.toList 
  |> List.filter (\(light, conns) -> Set.size conns == 2)
  |> List.map (\(light, conns) -> light)

findBorderLoop : LightId -> Pos -> Pos -> Set Int -> Set Int -> Dict LightId (Set LightId) -> List LightId -> List LightId
findBorderLoop light (x, y) (dx, dy) edges corners lookup border = 
  let 
    updatedEdges = Set.remove light edges 
    updatedBorder = light :: border 
    updatedLookup = Dict.remove light lookup 
    (dxx, dyy) = if Set.member light corners then (-dy, dx) else (dx, dy)
    connections = Dict.get light lookup |> Maybe.map (Set.toList) |> Maybe.withDefault []
    candidates = connections |> List.filter (\c -> Set.member c edges)
  in 
    case candidates of 
      [] -> List.reverse updatedBorder
      _ -> 
        let 
          chosen = candidates |> List.head |> Maybe.withDefault 0 
          pos = (x + dxx, y + dyy)
        in 
          findBorderLoop chosen pos (dxx, dyy) updatedEdges corners updatedLookup updatedBorder

findBorder : Dict LightId (Set LightId) -> Square 
findBorder lookup = 
  let 
    corners = findCorners lookup 
    light = corners |> List.head |> Maybe.withDefault 0
    edges = findEdges lookup |> Set.fromList
  in 
    findBorderLoop light (0, 0) (0, -1) edges (corners |> Set.fromList) lookup []

distinctElements : List a -> List a 
distinctElements lst = 
  case lst of 
    a :: b :: rest -> 
      if a == b then 
        distinctElements (b :: rest)
      else 
        a :: distinctElements (b :: rest)
    _ -> lst 

findSquaresLoop : Dict Int (Set Int) -> Set LightId -> List LightId -> List Square -> List LightId -> List Square
findSquaresLoop lookup seen outer squares inner = 
  case outer of 
    [] -> 
      let 
        distinct = inner |> List.reverse |> distinctElements 
        updatedSquares = distinct :: squares
        distinctStr = distinct |> List.map (String.fromInt) |> String.join ";"
        embeddedStr = "[" ++ distinctStr ++ "]"
      in 
        if List.length distinct <= 1 then updatedSquares |> List.reverse
        else 
          findSquaresLoop lookup seen distinct updatedSquares []
    it :: restOuter -> 
      let 
        updatedSeen = Set.insert it seen 
        excluded = Set.union seen (Set.fromList outer)
        outerStr = outer |> List.map (String.fromInt) |> String.join ","
        connections = Dict.get it lookup |> Maybe.withDefault Set.empty 
        candidates = Set.diff connections excluded |> Set.toList 
        candidatesStr = List.length candidates |> String.fromInt
        connectionsStr = connections |> Set.toList |> List.map (String.fromInt) |> String.join ","
        restOuterStr = List.length restOuter |> String.fromInt 
      in 
        -- (restOuterStr, [])
        case candidates of 
          [] -> findSquaresLoop lookup updatedSeen restOuter squares inner 
          [x] -> findSquaresLoop lookup updatedSeen restOuter squares (x :: inner)
          _ -> []

findSquares : Dict Int (Set Int) -> List Square
findSquares lookup = 
  let 
    border = findBorder lookup 
  in 
    findSquaresLoop lookup Set.empty border [border] []

-- let findLight light grid = 
--     Map.findKey (fun _ v -> v = light) grid 

-- let rotateAround center = 
--     Map.mapKey (fun (x, y) -> y, 2 * center - x)

-- let rotate (grid : Map<int*int, int>) =
--     let max = grid.Keys |> Seq.max |> fst
--     rotateAround (max / 2) grid 

-- let shift (dx, dy) = 
--     Map.mapKey (fun (x, y) -> x + dx, y + dy)

-- let mirror = 
--     Map.mapKey (fun (x, y) -> y, x)

-- let alignPos1 (x1, y1) grid = 
--     let _x1, _y1 = findLight 1 grid 
--     let dx, dy = x1 - _x1, y1 - _y1 
--     shift (dx, dy) grid 

-- let isAligned pos1 pos2 pos3 grid = 
--     findLight 1 grid = pos1 && findLight 2 grid = pos2 && findLight 3 grid = pos3 

mapGridKeys : (Pos -> Pos) -> Dict Pos LightId -> Dict Pos LightId 
mapGridKeys mapping grid = 
  grid 
  |> Dict.toList
  |> List.map (\(k, v) -> (mapping k, v))
  |> Dict.fromList 

rotateAround : Int -> Dict Pos LightId -> Dict Pos LightId 
rotateAround center grid = 
  grid |> mapGridKeys (\(x, y) -> (y, 2 * center - x))

rotateGrid : Dict Pos LightId -> Dict Pos LightId 
rotateGrid grid = 
  let 
    maxCoord = Dict.keys grid |> List.maximum |> Maybe.withDefault (0, 0) |> Tuple.first 
  in 
    rotateAround (maxCoord // 2) grid 

flipGrid : Dict Pos LightId -> Dict Pos LightId 
flipGrid grid = 
  grid |> mapGridKeys (\(x, y) -> (y, x))

shiftGrid : Pos -> Dict Pos LightId -> Dict Pos LightId 
shiftGrid (dx, dy) grid = 
  grid |> mapGridKeys (\(x, y) -> (x + dx, y + dy))

getTransformationFunction : (Int, Bool) -> ((Int, Bool), (Dict Pos LightId -> Dict Pos LightId)) 
getTransformationFunction (rotations, flipped) = 
  if rotations < 3 then 
    ((rotations + 1, flipped), rotateGrid)
  else if not flipped then 
    ((0, True), flipGrid)
  else 
    ((rotations, flipped), \g -> g)

tryAlign : Int -> Bool -> Dict Pos LightId -> (Bool, Dict Pos LightId)
tryAlign rotations flipped grid = 
  (False, Dict.empty)

startUntangling : Model -> Model  
startUntangling model = 
  let 
    squares = findSquares model.lookup 
    (current, remaining) = 
      case squares of 
        outer :: rest -> (outer, rest) 
        _ -> ([], [])
    dim = List.length current // 4
    debuggo = "FOUND " ++ (remaining |> List.length |> String.fromInt)
  in 
    { model 
    | dim = dim
    , currentSquare = current
    , remainingSquares = remaining
    , untangling = True }

updateUntangling : Model -> Model
updateUntangling untangling =
  case untangling.currentSquare of 
    it :: rest -> 
      let 
        (x, y) = untangling.position 
        updatedGrid = Dict.insert (x, y) it untangling.grid
        position2026 = if it == 2026 then Just (x, y) else untangling.position2026
      in 
        if untangling.dim == 0 then 
          { untangling 
          | grid = updatedGrid
          , position2026 = position2026
          , middleLight = Just it
          , untangled = True
          , tickInterval = defaultAlignTickInterval
          , paused = True }
        else 
          let 
            (x0, y0) = untangling.topCorner
            (dx, dy) = untangling.delta 
            dim = untangling.dim 
            (dxx, dyy) = if ((x - x0 + y - y0) |> modBy dim) == 0 then (-dy, dx) else (dx, dy)
            pos = (x + dxx, y + dyy)
          in 
            { untangling 
            | position = pos 
            , delta = (dxx, dyy)
            , currentSquare = rest
            , position2026 = position2026
            , grid = updatedGrid }
    [] -> 
      case untangling.remainingSquares of 
        [] -> { untangling | untangled = True, paused = True }
        square :: rest -> 
          let 
            dim = List.length square // 4
            (x, y) = untangling.topCorner 
            pos = (x + 1, y + 1)
          in 
            { untangling 
            | topCorner = pos
            , position = pos
            , delta = (0, -1)
            , dim = dim
            , currentSquare = square
            , remainingSquares = rest }

getAlignmentOffset : Dict Pos LightId -> Pos 
getAlignmentOffset grid = 
  let 
    (x1, y1) = alignmentPosLight1
    (xx1, yy1) = findLightPosition 1 grid 
  in 
    (x1 - xx1, y1 - yy1)

isAligned : Dict Pos LightId -> Bool
isAligned grid = 
  let 
    light1Pos = findLightPosition 1 grid 
    light2Pos = findLightPosition 2 grid 
    light3Pos = findLightPosition 3 grid 
  in 
    light1Pos == alignmentPosLight1 && light2Pos == alignmentPosLight2 && light3Pos == alignmentPosLight3

updateAligning : Model -> Model
updateAligning model = 
  let 
    (transformations, fn) = getTransformationFunction model.transformations
    transformedGrid = fn model.grid 
    alignmentOffset = getAlignmentOffset transformedGrid 
    maybeAlignedGrid = shiftGrid alignmentOffset transformedGrid
    aligned = isAligned maybeAlignedGrid 
  in 
    { model 
    | grid = transformedGrid
    , transformations = transformations
    , offset = alignmentOffset
    , position2026 = tryFindLightPosition 2026 maybeAlignedGrid
    , aligning = True
    , aligned = aligned }

updateStep : Model -> Model
updateStep model = 
  if model.aligned then 
    model 
  else if model.untangled then 
    updateAligning model 
  else if model.untangling then 
    updateUntangling model 
  else 
    startUntangling model 

updateTogglePlay : Model -> Model
updateTogglePlay model = 
  let 
    paused = not model.paused
  in 
    { model | paused = paused }

update : Msg -> Model -> (Model, Cmd Msg)
update msg model =
  case msg of
    Clear -> 
      (updateClear model, Cmd.none)
    Tick ->
      (updateStep model, Cmd.none)
    Step ->
      (updateStep model, Cmd.none)
    Faster -> 
      ({model | tickInterval = model.tickInterval / 2 }, Cmd.none)
    Slower -> 
      ({model | tickInterval = model.tickInterval * 2 }, Cmd.none)
    TogglePlay -> 
      (updateTogglePlay model, Cmd.none)
    UseInput -> 
      (initModel Input, Cmd.none)
    UseSample -> 
      (initModel Sample, Cmd.none)

-- SUBSCRIPTIONS

subscriptions : Model -> Sub Msg
subscriptions model =
  let 
    tickSub = if model.paused then Sub.none else Time.every model.tickInterval (\_ -> Tick)
  in 
    tickSub

-- VIEW

toLightElement : Int -> Int -> Pos -> Pos -> LightId -> Html Msg 
toLightElement maxLight scale (xOff, yOff) (xPos, yPos) light = 
  let 
    xVal = scale * xPos
    yVal = scale * yPos 
    sideStr = String.fromInt scale 
    opacity = toFloat light / toFloat maxLight 
    opacityStr = String.fromFloat opacity
    colorStr = 
      if opacity == 1 then "yellow"
      else "currentColor"
    titleText = "(" ++ String.fromInt (xPos + xOff) ++ "," ++ String.fromInt (yPos + yOff) ++ "):" ++ String.fromInt light 
    titleElement = Svg.title [] [ Html.text titleText ]
  in
    Svg.rect
      [ Svg.Attributes.x (String.fromInt xVal)
      , Svg.Attributes.y (String.fromInt yVal)
      , Svg.Attributes.width sideStr
      , Svg.Attributes.height sideStr
      , Svg.Attributes.opacity opacityStr
      , Svg.Attributes.fill colorStr ]
      [
        titleElement
      ]

toAlignmentElement : Int -> Pos -> Pos -> Pos -> Html Msg
toAlignmentElement scale (xOff, yOff) (xGrid, yGrid) (xAlign, yAlign) = 
  let 
    xVal = scale * xGrid
    yVal = scale * yGrid
    (x, y) = (xGrid + xOff, yGrid + yOff)
    aligned = (x, y) == (xAlign, yAlign)
    sideStr = "10"
    strokeColor = if aligned then "#5cff5f" else "#ff6666"
  in 
    Svg.rect
      [ Svg.Attributes.x (String.fromInt xVal)
      , Svg.Attributes.y (String.fromInt yVal)
      , Svg.Attributes.width sideStr
      , Svg.Attributes.height sideStr
      , Svg.Attributes.strokeWidth "1"
      , Svg.Attributes.stroke strokeColor
      , Svg.Attributes.fill "none" ]
      []

toAlignmentElementList : Int -> Pos -> Dict Pos LightId -> List (Html Msg) 
toAlignmentElementList scale offset grid = 
  let 
    light1Pos = findLightPosition 1 grid 
    light2Pos = findLightPosition 2 grid 
    light3Pos = findLightPosition 3 grid 
  in 
    [ toAlignmentElement scale offset light1Pos alignmentPosLight1
    , toAlignmentElement scale offset light2Pos alignmentPosLight2
    , toAlignmentElement scale offset light3Pos alignmentPosLight3 ]

toSvg : Model -> Html Msg 
toSvg model = 
  let
    gridElements = 
      model.grid 
      |> Dict.toList 
      |> List.map (\(pos, light) -> toLightElement 2026 10 model.offset pos light)
    alignmentElements = 
      if model.aligning then toAlignmentElementList 10 model.offset model.grid else []
    elements = gridElements ++ alignmentElements
  in 
    Svg.svg
      [ viewBox ("0 0 410 410")
      , width "410"
      , height "410"
      -- , Svg.Attributes.style "background-color:white" 
      ]
      elements

tryFindLightPosition : LightId -> Dict Pos LightId -> Maybe Pos 
tryFindLightPosition light grid = 
  let 
    dict = Dict.filter (\p id -> id == light) grid 
  in 
    if Dict.isEmpty dict then Nothing 
    else 
      dict |> Dict.keys |> List.head  

findLightPosition : LightId -> Dict Pos LightId -> Pos 
findLightPosition light grid = 
  tryFindLightPosition light grid |> Maybe.withDefault (0, 0)

view : Model -> Html Msg
view model =
  let
    elements = [ toSvg model ]    
    textFontSize =
      case model.dataSource of 
        Sample -> "24px"
        Input -> "8px"
    playButtonText = 
      if model.untangled then "Align" else "Untangle"
    lookup = model.lookup 
    grid = model.grid 
    debug = model.debug ++ String.fromInt (Dict.size grid)
    middleLightStr = 
      case model.middleLight of 
        Just light -> String.fromInt light 
        Nothing -> "?"
    pos2026Str = 
      case model.position2026 of
        Just (x, y) -> "(" ++ String.fromInt x ++ "," ++ String.fromInt y ++ ")" 
        Nothing -> "(?, ?)"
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
              , Html.Attributes.style "padding" "10px"]
              [ Html.div [] [Html.text "Advent of Code 2026" ]
              , Html.div [] [Html.text "Day 6: Obscured Airfield" ] ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "padding-bottom" "10px" ]
              [ Html.a 
                [ Html.Attributes.href "https://adventofcode.com/2026/day/6" ] 
                [ Html.text "https://adventofcode.com/2026/day/6" ]
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center" ]
              [ 
                Html.input 
                [ Html.Attributes.type_ "radio", onClick UseInput, Html.Attributes.checked (model.dataSource == Input) ] 
                []
              , Html.label [] [ Html.text "Input" ]
              , Html.input 
                [ Html.Attributes.type_ "radio", onClick UseSample, Html.Attributes.checked (model.dataSource == Sample) ] 
                []
              , Html.label [] [ Html.text "Sample" ]
            ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "padding" "10px" ]
              [ Html.button 
                [ Html.Attributes.style "width" "80px", onClick Clear ] 
                [ Html.text "Reset" ]
              , Html.button 
                [ Html.Attributes.style "width" "80px", onClick Slower ] 
                [ Html.text "Slower" ]
              , Html.button 
                [ Html.Attributes.style "width" "80px", onClick TogglePlay ] 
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
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Courier New"
              , Html.Attributes.style "font-size" "16px" ] 
              [ 
                Html.div [] [ Html.text ("Middle: " ++ middleLightStr) ]
              , Html.div [] [ Html.text ("2026: " ++ pos2026Str) ]
              , Html.div [] [ Html.text ("Aligned: " ++ if model.aligned then "True" else "False") ]
              -- , Html.div [] [ Html.text debugStr ]
              ] ]
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Source Code Pro, monospace"
              , Html.Attributes.style "font-size" textFontSize
              , Html.Attributes.style "padding" "10px" ] 
              [ 
                Html.div [
                  Html.Attributes.align "center" 
                , Html.Attributes.style "max-width" "100%"
                ] elements
              ] ] 
      , Html.tr 
          []
          [ Html.td 
              [ Html.Attributes.align "center"
              , Html.Attributes.style "font-family" "Source Code Pro, monospace"
              , Html.Attributes.style "font-size" "24px"
              , Html.Attributes.style "padding" "0px" ] 
              [ 
                -- Html.div [] [ Html.text (model.moves |> List.length |> String.fromInt ) ]
              -- , Html.div [] [ Html.text (String.fromInt model.position) ]
                Html.div [] [ Html.text debug ]
              -- , Html.div [] [ Html.text debug2 ]
              -- , Html.div [] [ Html.text debug3 ]
              -- , Html.div [] [ Html.text debug4 ]
              -- , Html.div [] [ Html.text debug5 ]
              -- , Html.div [] [ Html.text debug6 ]
              -- , Html.div [] [ Html.text debug7 ]
              -- , Html.div [] [ Html.text debug8 ]
              -- , Html.div [] [ Html.text debug9 ]
              -- , Html.div [] [ Html.text debug10 ]
              -- , Html.div [] [ Html.text debug11 ]
              -- , Html.div [] [ Html.text debug12 ]
              -- , Html.div [] [ Html.text debug13 ]
              -- , Html.div [] [ Html.text debug14 ]
              -- , Html.div [] [ Html.text debug15 ]
              -- , Html.div [] [ Html.text debug16 ]
              -- , Html.div [] [ Html.text model.message ]
              ] ] 
              ]
