# 본분석 전체. 패널이 확정된 뒤 프로젝트 폴더에서 실행. 이미 있는 모형 결과는 건너뛰므로 끊겨도 다시 돌리면 이어짐
Set-Location (Join-Path $PSScriptRoot '..\..'); $R = 'C:\Program Files\R\R-4.3.3\bin\Rscript.exe'; $od = if ($env:OUT_DIR) { $env:OUT_DIR } else { '분석/결과' }; $log = Join-Path $od '기록'
New-Item -ItemType Directory -Force $log | Out-Null; $env:OPENBLAS_NUM_THREADS = '2'; $env:OMP_NUM_THREADS = '2'
function Invoke-Pool($jobs, $max) { $run = @()
  foreach ($j in $jobs) { while (@($run | Where-Object { -not $_.HasExited }).Count -ge $max) { Start-Sleep 2 }
    $nm = ($j -join '_') -replace '[\\/:]', '-'; $run += Start-Process $R -ArgumentList $j -NoNewWindow -PassThru -RedirectStandardOutput "$log\$nm.txt" -RedirectStandardError "$log\$nm.err" }
  $run | Wait-Process }
Invoke-Pool @(, @('분석/코드/03_지수검증.R'); , @('분석/코드/05_비교방법.R'); , @('분석/코드/고윳값.R')) 3
& C:\Python\python.exe 분석/코드/06_기계학습.py *> "$log\06.txt"
$jobs = foreach ($v in 'full', 'noC', 'noSp', 'noJump', 'noNat', 'from2011', 'om2', 'om05') { foreach ($t in 2020, 2019, 2018, 2017, 2016, 2015, 2014, 2013) { , @('분석/코드/04_모형.R', "$t", $v) } }
Invoke-Pool $jobs 3
Invoke-Pool (2013..2020 | ForEach-Object { , @('분석/코드/07_채점.R', "$_") }) 4
Invoke-Pool @(, @('분석/코드/07_채점.R')) 1
"모형 결과 $(@(Get-ChildItem $od -Filter '모형_*.csv').Count)/64, 점수 $(Test-Path (Join-Path $od '점수.csv'))"
