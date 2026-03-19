<!DOCTYPE HTML PUBLIC "-//W3C//DTD HTML 4.0 Transitional//EN">

<html>
<head>
<title>Screenshots of ICC Locator</title>
</head>
<body>
<center>

Screenshots <a href="pic.php?id=1">1</a> | <a href="pic.php?id=2">2</a> | <a href="pic.php?id=3">3</a> <br><br>
<?php
$id = isset($_GET['id']) ? $_GET['id'] : "1";

echo "<img src='screen".$id."-large.gif' border=0 alt='Screenshot'>";

?>
</center>


</body>
</html>
