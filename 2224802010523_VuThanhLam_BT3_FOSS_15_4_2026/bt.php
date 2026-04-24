<?php
declare(strict_types=1);

function h(string $value): string
{
	return htmlspecialchars($value, ENT_QUOTES, 'UTF-8');
}

function formatNumber(float|int $value): string
{
	if (is_int($value)) {
		return (string) $value;
	}

	if (abs($value - round($value)) < 1e-9) {
		return (string) (int) round($value);
	}

	$formatted = rtrim(rtrim(number_format($value, 6, '.', ''), '0'), '.');
	return $formatted === '-0' ? '0' : $formatted;
}

function matrixToHtmlTable(array $matrix): string
{
	$html = '<table class="matrix-table">';
	foreach ($matrix as $row) {
		$html .= '<tr>';
		foreach ($row as $cell) {
			$html .= '<td>' . h(formatNumber((float) $cell)) . '</td>';
		}
		$html .= '</tr>';
	}
	$html .= '</table>';

	return $html;
}

function parsePositiveInt(string $field, string $label, int $min, int $max, array &$errors): ?int
{
	if ($field === '' || filter_var($field, FILTER_VALIDATE_INT) === false) {
		$errors[] = "$label phải là số nguyên.";
		return null;
	}

	$value = (int) $field;
	if ($value < $min || $value > $max) {
		$errors[] = "$label phải nằm trong khoảng $min đến $max.";
		return null;
	}

	return $value;
}

function parseMatrix(string $raw, int $m, int $n, string $name, array &$errors): ?array
{
	$lines = preg_split('/\r\n|\r|\n/', trim($raw));
	if ($lines === false) {
		$errors[] = "Không thể đọc dữ liệu $name.";
		return null;
	}

	$lines = array_values(array_filter($lines, static fn($line) => trim((string) $line) !== ''));
	if (count($lines) !== $m) {
		$errors[] = "$name phải có đúng $m dòng dữ liệu.";
		return null;
	}

	$matrix = [];
	foreach ($lines as $i => $line) {
		$normalized = preg_replace('/[,;\t]+/', ' ', trim((string) $line));
		if ($normalized === null) {
			$errors[] = "$name chứa ký tự không hợp lệ ở dòng " . ($i + 1) . ".";
			return null;
		}

		$parts = preg_split('/\s+/', $normalized);
		if ($parts === false || count($parts) !== $n) {
			$errors[] = "$name dòng " . ($i + 1) . " phải có đúng $n phần tử.";
			return null;
		}

		$row = [];
		foreach ($parts as $j => $part) {
			if (!is_numeric($part)) {
				$errors[] = "$name có phần tử không phải số ở dòng " . ($i + 1) . ", cột " . ($j + 1) . ".";
				return null;
			}
			$row[] = (float) $part;
		}
		$matrix[] = $row;
	}

	return $matrix;
}

function determinant(array $matrix): float
{
	$n = count($matrix);
	$det = 1.0;
	$swapCount = 0;

	for ($i = 0; $i < $n; $i++) {
		$pivot = $i;
		for ($r = $i + 1; $r < $n; $r++) {
			if (abs($matrix[$r][$i]) > abs($matrix[$pivot][$i])) {
				$pivot = $r;
			}
		}

		if (abs($matrix[$pivot][$i]) < 1e-12) {
			return 0.0;
		}

		if ($pivot !== $i) {
			[$matrix[$i], $matrix[$pivot]] = [$matrix[$pivot], $matrix[$i]];
			$swapCount++;
		}

		$pivotValue = $matrix[$i][$i];
		$det *= $pivotValue;

		for ($r = $i + 1; $r < $n; $r++) {
			$factor = $matrix[$r][$i] / $pivotValue;
			for ($c = $i; $c < $n; $c++) {
				$matrix[$r][$c] -= $factor * $matrix[$i][$c];
			}
		}
	}

	if ($swapCount % 2 !== 0) {
		$det *= -1;
	}

	return $det;
}

function sortMatrixDesc(array $matrix): array
{
	$m = count($matrix);
	$n = count($matrix[0]);
	$flat = [];

	foreach ($matrix as $row) {
		foreach ($row as $value) {
			$flat[] = (float) $value;
		}
	}

	rsort($flat, SORT_NUMERIC);

	$result = [];
	$idx = 0;
	for ($i = 0; $i < $m; $i++) {
		$row = [];
		for ($j = 0; $j < $n; $j++) {
			$row[] = $flat[$idx++];
		}
		$result[] = $row;
	}

	return $result;
}

function addMatrices(array $a, array $b): array
{
	$result = [];
	for ($i = 0, $m = count($a); $i < $m; $i++) {
		$row = [];
		for ($j = 0, $n = count($a[0]); $j < $n; $j++) {
			$row[] = $a[$i][$j] + $b[$i][$j];
		}
		$result[] = $row;
	}
	return $result;
}

function subtractMatrices(array $a, array $b): array
{
	$result = [];
	for ($i = 0, $m = count($a); $i < $m; $i++) {
		$row = [];
		for ($j = 0, $n = count($a[0]); $j < $n; $j++) {
			$row[] = $a[$i][$j] - $b[$i][$j];
		}
		$result[] = $row;
	}
	return $result;
}

function multiplyMatrices(array $a, array $b): array
{
	$m = count($a);
	$k = count($a[0]);
	$n = count($b[0]);

	$result = array_fill(0, $m, array_fill(0, $n, 0.0));
	for ($i = 0; $i < $m; $i++) {
		for ($j = 0; $j < $n; $j++) {
			$sum = 0.0;
			for ($t = 0; $t < $k; $t++) {
				$sum += $a[$i][$t] * $b[$t][$j];
			}
			$result[$i][$j] = $sum;
		}
	}

	return $result;
}

function isMagicSquare(array $matrix): bool
{
	$n = count($matrix);
	if ($n === 0 || count($matrix[0]) !== $n) {
		return false;
	}

	foreach ($matrix as $row) {
		if (count($row) !== $n) {
			return false;
		}
	}

	$target = array_sum($matrix[0]);

	for ($i = 0; $i < $n; $i++) {
		$rowSum = array_sum($matrix[$i]);
		if (abs($rowSum - $target) > 1e-9) {
			return false;
		}
	}

	for ($j = 0; $j < $n; $j++) {
		$colSum = 0.0;
		for ($i = 0; $i < $n; $i++) {
			$colSum += $matrix[$i][$j];
		}
		if (abs($colSum - $target) > 1e-9) {
			return false;
		}
	}

	$mainDiag = 0.0;
	$secondaryDiag = 0.0;
	for ($i = 0; $i < $n; $i++) {
		$mainDiag += $matrix[$i][$i];
		$secondaryDiag += $matrix[$i][$n - $i - 1];
	}

	return abs($mainDiag - $target) <= 1e-9 && abs($secondaryDiag - $target) <= 1e-9;
}

function generateOddMagicSquare(int $n): array
{
	$magic = array_fill(0, $n, array_fill(0, $n, 0));
	$num = 1;
	$i = 0;
	$j = intdiv($n, 2);

	while ($num <= $n * $n) {
		$magic[$i][$j] = $num;
		$num++;

		$nextI = ($i - 1 + $n) % $n;
		$nextJ = ($j + 1) % $n;

		if ($magic[$nextI][$nextJ] !== 0) {
			$i = ($i + 1) % $n;
		} else {
			$i = $nextI;
			$j = $nextJ;
		}
	}

	return $magic;
}

function generateDoublyEvenMagicSquare(int $n): array
{
	$magic = [];
	$value = 1;
	for ($i = 0; $i < $n; $i++) {
		$row = [];
		for ($j = 0; $j < $n; $j++) {
			$row[] = $value++;
		}
		$magic[] = $row;
	}

	$limit = $n * $n + 1;
	for ($i = 0; $i < $n; $i++) {
		for ($j = 0; $j < $n; $j++) {
			if (($i % 4 === $j % 4) || (($i % 4) + ($j % 4) === 3)) {
				$magic[$i][$j] = $limit - $magic[$i][$j];
			}
		}
	}

	return $magic;
}

function generateSinglyEvenMagicSquare(int $n): array
{
	$m = intdiv($n, 2);
	$sub = generateOddMagicSquare($m);
	$add = $m * $m;

	$magic = array_fill(0, $n, array_fill(0, $n, 0));

	for ($i = 0; $i < $m; $i++) {
		for ($j = 0; $j < $m; $j++) {
			$magic[$i][$j] = $sub[$i][$j];
			$magic[$i][$j + $m] = $sub[$i][$j] + 2 * $add;
			$magic[$i + $m][$j] = $sub[$i][$j] + 3 * $add;
			$magic[$i + $m][$j + $m] = $sub[$i][$j] + $add;
		}
	}

	$k = intdiv($m - 1, 2);

	for ($i = 0; $i < $m; $i++) {
		for ($j = 0; $j < $k; $j++) {
			[$magic[$i][$j], $magic[$i + $m][$j]] = [$magic[$i + $m][$j], $magic[$i][$j]];
		}
	}

	for ($i = 0; $i < $m; $i++) {
		for ($j = $m - $k + 1; $j < $m; $j++) {
			[$magic[$i][$j + $m], $magic[$i + $m][$j + $m]] = [$magic[$i + $m][$j + $m], $magic[$i][$j + $m]];
		}
	}

	[$magic[$k][0], $magic[$k + $m][0]] = [$magic[$k + $m][0], $magic[$k][0]];
	[$magic[$k][$k], $magic[$k + $m][$k]] = [$magic[$k + $m][$k], $magic[$k][$k]];

	return $magic;
}

function generateMagicSquare(int $n): ?array
{
	if ($n < 1) {
		return null;
	}

	if ($n === 1) {
		return [[1]];
	}

	if ($n === 2) {
		return null;
	}

	if ($n % 2 === 1) {
		return generateOddMagicSquare($n);
	}

	if ($n % 4 === 0) {
		return generateDoublyEvenMagicSquare($n);
	}

	return generateSinglyEvenMagicSquare($n);
}

$form1 = [
	'm' => '3',
	'n' => '3',
	'matrix_a' => "2 7 6\n9 5 1\n4 3 8",
];

$form2 = [
	'm1' => '2',
	'n1' => '2',
	'm2' => '2',
	'n2' => '2',
	'matrix_b' => "1 2\n3 4",
	'matrix_c' => "5 6\n7 8",
];

$form3 = [
	'magic_n' => '5',
];

$errors1 = [];
$errors2 = [];
$errors3 = [];

$resultA = null;
$sortedA = null;
$detA = null;
$magicCheck = null;

$resultB = null;
$resultC = null;
$sumBC = null;
$diffBC = null;
$prodBC = null;
$canAddSub = false;
$canMultiply = false;

$generatedMagic = null;

if ($_SERVER['REQUEST_METHOD'] === 'POST') {
	$action = $_POST['action'] ?? '';

	if ($action === 'matrix_a') {
		$form1['m'] = trim((string) ($_POST['m'] ?? ''));
		$form1['n'] = trim((string) ($_POST['n'] ?? ''));
		$form1['matrix_a'] = trim((string) ($_POST['matrix_a'] ?? ''));

		$m = parsePositiveInt($form1['m'], 'Số dòng m', 1, 20, $errors1);
		$n = parsePositiveInt($form1['n'], 'Số cột n', 1, 20, $errors1);

		if ($m !== null && $n !== null) {
			$matrixA = parseMatrix($form1['matrix_a'], $m, $n, 'Ma trận A', $errors1);
			if ($matrixA !== null) {
				$resultA = $matrixA;
				$sortedA = sortMatrixDesc($matrixA);

				if ($m === $n) {
					$detA = determinant($matrixA);
					$magicCheck = isMagicSquare($matrixA);
				}
			}
		}
	}

	if ($action === 'matrix_bc') {
		$form2['m1'] = trim((string) ($_POST['m1'] ?? ''));
		$form2['n1'] = trim((string) ($_POST['n1'] ?? ''));
		$form2['m2'] = trim((string) ($_POST['m2'] ?? ''));
		$form2['n2'] = trim((string) ($_POST['n2'] ?? ''));
		$form2['matrix_b'] = trim((string) ($_POST['matrix_b'] ?? ''));
		$form2['matrix_c'] = trim((string) ($_POST['matrix_c'] ?? ''));

		$m1 = parsePositiveInt($form2['m1'], 'Số dòng ma trận B', 1, 20, $errors2);
		$n1 = parsePositiveInt($form2['n1'], 'Số cột ma trận B', 1, 20, $errors2);
		$m2 = parsePositiveInt($form2['m2'], 'Số dòng ma trận C', 1, 20, $errors2);
		$n2 = parsePositiveInt($form2['n2'], 'Số cột ma trận C', 1, 20, $errors2);

		if ($m1 !== null && $n1 !== null && $m2 !== null && $n2 !== null) {
			$matrixB = parseMatrix($form2['matrix_b'], $m1, $n1, 'Ma trận B', $errors2);
			$matrixC = parseMatrix($form2['matrix_c'], $m2, $n2, 'Ma trận C', $errors2);

			if ($matrixB !== null && $matrixC !== null) {
				$resultB = $matrixB;
				$resultC = $matrixC;

				$canAddSub = ($m1 === $m2 && $n1 === $n2);
				$canMultiply = ($n1 === $m2);

				if ($canAddSub) {
					$sumBC = addMatrices($matrixB, $matrixC);
					$diffBC = subtractMatrices($matrixB, $matrixC);
				}

				if ($canMultiply) {
					$prodBC = multiplyMatrices($matrixB, $matrixC);
				}
			}
		}
	}

	if ($action === 'generate_magic') {
		$form3['magic_n'] = trim((string) ($_POST['magic_n'] ?? ''));
		$nMagic = parsePositiveInt($form3['magic_n'], 'Bậc n', 1, 25, $errors3);

		if ($nMagic !== null) {
			$generatedMagic = generateMagicSquare($nMagic);
			if ($generatedMagic === null) {
				$errors3[] = 'Không tồn tại ma phương bậc 2.';
			}
		}
	}
}
?>
<!doctype html>
<html lang="vi">
<head>
	<meta charset="UTF-8">
	<meta name="viewport" content="width=device-width, initial-scale=1.0">
	<title>Chuyên đề ma trận</title>
	<style>
		:root {
			--bg: #f7f9ff;
			--card: #ffffff;
			--ink: #1f2a44;
			--muted: #5f6b85;
			--line: #d7deee;
			--accent: #007f5f;
			--accent-soft: #e4f6f0;
			--danger: #b42318;
			--danger-soft: #fee4e2;
			--shadow: 0 12px 24px rgba(19, 40, 82, 0.08);
		}

		* { box-sizing: border-box; }

		body {
			margin: 0;
			font-family: "Segoe UI", Tahoma, Geneva, Verdana, sans-serif;
			color: var(--ink);
			background:
				radial-gradient(circle at top right, #daf4ff 0%, transparent 40%),
				radial-gradient(circle at bottom left, #e5ffe8 0%, transparent 45%),
				var(--bg);
		}

		.container {
			width: min(1100px, 94vw);
			margin: 30px auto;
			display: grid;
			gap: 20px;
		}

		.header {
			background: linear-gradient(120deg, #005f73, #0a9396);
			color: #fff;
			border-radius: 16px;
			padding: 24px;
			box-shadow: var(--shadow);
		}

		.header h1 {
			margin: 0 0 8px;
			font-size: clamp(24px, 3vw, 34px);
		}

		.header p {
			margin: 0;
			opacity: 0.92;
		}

		.card {
			background: var(--card);
			border: 1px solid var(--line);
			border-radius: 16px;
			box-shadow: var(--shadow);
			padding: 18px;
		}

		.card h2 {
			margin: 0 0 12px;
			font-size: 22px;
			color: #0b3a53;
		}

		.grid {
			display: grid;
			grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
			gap: 12px;
		}

		label {
			display: block;
			font-weight: 600;
			margin-bottom: 6px;
		}

		input, textarea, button {
			width: 100%;
			border: 1px solid #b8c4de;
			border-radius: 10px;
			padding: 10px 12px;
			font-size: 14px;
			color: var(--ink);
			background: #fff;
		}

		textarea {
			min-height: 120px;
			resize: vertical;
			font-family: Consolas, "Courier New", monospace;
		}

		button {
			margin-top: 12px;
			background: var(--accent);
			color: #fff;
			border: none;
			cursor: pointer;
			font-weight: 700;
		}

		button:hover { filter: brightness(0.95); }

		.hint {
			color: var(--muted);
			font-size: 13px;
			margin-top: 8px;
		}

		.messages {
			margin: 12px 0;
			border-radius: 10px;
			padding: 10px 12px;
		}

		.messages.error {
			background: var(--danger-soft);
			color: var(--danger);
			border: 1px solid #fda29b;
		}

		.messages.ok {
			background: var(--accent-soft);
			color: #05603a;
			border: 1px solid #7cd4b5;
		}

		.messages ul {
			margin: 0;
			padding-left: 18px;
		}

		.result-grid {
			display: grid;
			grid-template-columns: repeat(auto-fit, minmax(250px, 1fr));
			gap: 12px;
			margin-top: 12px;
		}

		.result-item {
			border: 1px dashed #b9c8e8;
			border-radius: 12px;
			padding: 10px;
			background: #fbfdff;
		}

		.result-item h3 {
			margin: 0 0 8px;
			font-size: 16px;
			color: #12355b;
		}

		.matrix-table {
			border-collapse: collapse;
			width: 100%;
		}

		.matrix-table td {
			border: 1px solid #b7c8ea;
			text-align: center;
			padding: 7px;
			min-width: 36px;
			background: #fff;
			font-family: Consolas, "Courier New", monospace;
		}

		@media (max-width: 640px) {
			.container { margin: 16px auto; }
			.card { padding: 14px; }
		}
	</style>
</head>
<body>
	<div class="container">
		<section class="header">
			<h1>Chuyên đề ma trận</h1>
			<p>Nhập dữ liệu ma trận, kiểm tra điều kiện và xem kết quả xử lý trực tiếp trên trang web.</p>
		</section>

		<section class="card">
			<h2>Làm việc với một ma trận A kích thước m x n</h2>
			<form method="post">
				<input type="hidden" name="action" value="matrix_a">
				<div class="grid">
					<div>
						<label for="m">Số dòng m</label>
						<input id="m" name="m" value="<?= h($form1['m']) ?>">
					</div>
					<div>
						<label for="n">Số cột n</label>
						<input id="n" name="n" value="<?= h($form1['n']) ?>">
					</div>
				</div>

				<div style="margin-top: 10px;">
					<label for="matrix_a">Nhập ma trận A</label>
					<textarea id="matrix_a" name="matrix_a" placeholder="Mỗi dòng là một hàng, các phần tử ngăn cách bởi khoảng trắng."><?= h($form1['matrix_a']) ?></textarea>
					<div class="hint">Ví dụ: 1 2 3 hoặc 1,2,3 hoặc 1;2;3 đều hợp lệ.</div>
				</div>

				<button type="submit">Xử lý ma trận A</button>
			</form>

			<?php if ($errors1 !== []): ?>
				<div class="messages error">
					<ul>
						<?php foreach ($errors1 as $error): ?>
							<li><?= h($error) ?></li>
						<?php endforeach; ?>
					</ul>
				</div>
			<?php endif; ?>

			<?php if ($resultA !== null): ?>
				<div class="result-grid">
					<div class="result-item">
						<h3>Ma trận A</h3>
						<?= matrixToHtmlTable($resultA) ?>
					</div>
					<div class="result-item">
						<h3>Ma trận A sau khi sắp xếp giảm dần</h3>
						<?= matrixToHtmlTable($sortedA) ?>
					</div>
				</div>

				<?php if ($detA !== null): ?>
					<div class="messages ok">
						<strong>Định thức ma trận A:</strong> <?= h(formatNumber($detA)) ?>
					</div>
				<?php endif; ?>

				<?php if ($magicCheck !== null): ?>
					<div class="messages <?= $magicCheck ? 'ok' : 'error' ?>">
						<strong>Kiểm tra ma phương:</strong> <?= $magicCheck ? 'Ma trận A là ma phương.' : 'Ma trận A không phải ma phương.' ?>
					</div>
				<?php endif; ?>

				<?php if ($detA === null && $magicCheck === null): ?>
					<div class="messages error">Ma trận A không vuông, không thể tính định thức và không kiểm tra ma phương.</div>
				<?php endif; ?>
			<?php endif; ?>
		</section>

		<section class="card">
			<h2>Nhập 2 ma trận B và C: tính tổng, hiệu, tích</h2>
			<form method="post">
				<input type="hidden" name="action" value="matrix_bc">

				<div class="grid">
					<div>
						<label for="m1">Ma trận B - số dòng</label>
						<input id="m1" name="m1" value="<?= h($form2['m1']) ?>">
					</div>
					<div>
						<label for="n1">Ma trận B - số cột</label>
						<input id="n1" name="n1" value="<?= h($form2['n1']) ?>">
					</div>
					<div>
						<label for="m2">Ma trận C - số dòng</label>
						<input id="m2" name="m2" value="<?= h($form2['m2']) ?>">
					</div>
					<div>
						<label for="n2">Ma trận C - số cột</label>
						<input id="n2" name="n2" value="<?= h($form2['n2']) ?>">
					</div>
				</div>

				<div class="grid" style="margin-top: 10px;">
					<div>
						<label for="matrix_b">Nhập ma trận B</label>
						<textarea id="matrix_b" name="matrix_b"><?= h($form2['matrix_b']) ?></textarea>
					</div>
					<div>
						<label for="matrix_c">Nhập ma trận C</label>
						<textarea id="matrix_c" name="matrix_c"><?= h($form2['matrix_c']) ?></textarea>
					</div>
				</div>

				<button type="submit">Tính toán B và C</button>
			</form>

			<?php if ($errors2 !== []): ?>
				<div class="messages error">
					<ul>
						<?php foreach ($errors2 as $error): ?>
							<li><?= h($error) ?></li>
						<?php endforeach; ?>
					</ul>
				</div>
			<?php endif; ?>

			<?php if ($resultB !== null && $resultC !== null): ?>
				<div class="result-grid">
					<div class="result-item">
						<h3>Ma trận B</h3>
						<?= matrixToHtmlTable($resultB) ?>
					</div>
					<div class="result-item">
						<h3>Ma trận C</h3>
						<?= matrixToHtmlTable($resultC) ?>
					</div>
				</div>

				<?php if ($canAddSub): ?>
					<div class="result-grid">
						<div class="result-item">
							<h3>B + C</h3>
							<?= matrixToHtmlTable($sumBC) ?>
						</div>
						<div class="result-item">
							<h3>B - C</h3>
							<?= matrixToHtmlTable($diffBC) ?>
						</div>
					</div>
				<?php else: ?>
					<div class="messages error">Không thể tính tổng/hiệu vì kích thước B và C khác nhau.</div>
				<?php endif; ?>

				<?php if ($canMultiply): ?>
					<div class="result-item" style="margin-top: 12px;">
						<h3>B x C</h3>
						<?= matrixToHtmlTable($prodBC) ?>
					</div>
				<?php else: ?>
					<div class="messages error">Không thể tính tích B x C vì số cột của B khác số dòng của C.</div>
				<?php endif; ?>
			<?php endif; ?>
		</section>

		<section class="card">
			<h2>Tạo ma phương bậc n</h2>
			<form method="post">
				<input type="hidden" name="action" value="generate_magic">
				<div class="grid">
					<div>
						<label for="magic_n">Nhập bậc n</label>
						<input id="magic_n" name="magic_n" value="<?= h($form3['magic_n']) ?>">
					</div>
				</div>
				<button type="submit">Tạo ma phương</button>
			</form>

			<?php if ($errors3 !== []): ?>
				<div class="messages error">
					<ul>
						<?php foreach ($errors3 as $error): ?>
							<li><?= h($error) ?></li>
						<?php endforeach; ?>
					</ul>
				</div>
			<?php endif; ?>

			<?php if ($generatedMagic !== null): ?>
				<div class="messages ok">
					Đã tạo ma phương bậc <?= h($form3['magic_n']) ?>.
				</div>
				<div class="result-item">
					<h3>Ma phương</h3>
					<?= matrixToHtmlTable($generatedMagic) ?>
				</div>
			<?php endif; ?>
		</section>
	</div>
</body>
</html>
