# ROADMAP02 smoke suite. Run from the repository root:
#   powershell -ExecutionPolicy Bypass -File tests\run_roadmap02.ps1
# Each case checks the exit code and, where given, a golden file or a stdout
# pattern - so a script that silently stops early cannot pass on exit code alone.
$exe = '.\bin\tyro.exe'
$cases = @(
    @{ Script='tests\roadmap02_p0_api_test.tyro';        Flag='--exit';  Code=0; Golden='roadmap02_p0_api_out.txt';        Pattern='ALL P0-1 API CHECKS PASSED' },
    @{ Script='tests\roadmap02_p0_sound_test.tyro';      Flag='--exit';  Code=0; Stdout='sound duration 2000000000 ms is too long' },
    @{ Script='tests\roadmap02_p0_feedback_test.tyro';   Flag='--exit:2'; Code=0; Stdout='feedback test survived' },
    @{ Script='tests\roadmap02_p0_robustness_test.tyro'; Flag='--exit';  Code=0; Golden='roadmap02_p0_robustness_out.txt'; Pattern='ALL P0-4 ROBUSTNESS CHECKS PASSED' },
    @{ Script='tests\roadmap02_p0_watchdog_test.tyro';   Flag='--exit:5'; Code=1; Stdout='Callback took too long' },
    @{ Script='tests\syntax_error_audit.tyro';           Flag='--exit';  Code=1; Stdout='tyro_script:4: unexpected symbol' },
    @{ Script='tests\test_cli_exit_script.tyro';         Flag='--exit';  Code=0; Stdout='cli-exit-script done' },
    @{ Script='demos\bounce_demo.tyro';                  Flag='--exit:2'; Code=0 },
    @{ Script='demos\animated_demo.tyro';                Flag='--exit:2'; Code=0 },
    @{ Script='demos\sound.tyro';                        Flag='--exit:2'; Code=0 },
    @{ Script='demos\first_game.tyro';                   Flag='--exit:2'; Code=0 },
    @{ Script='tests\roadmap02_p1_scene_test.tyro';      Flag='--exit:3'; Code=0; Golden='roadmap02_p1_scene_out.txt';   Pattern='ALL P1-4 SCENE CHECKS PASSED' },
    @{ Script='tests\roadmap02_p1_pause_test.tyro';      Flag='--exit:3'; Code=0; Golden='roadmap02_p1_pause_out.txt';   Pattern='ALL P1-4 PAUSE CHECKS PASSED' },
    @{ Script='tests\roadmap02_p1_restart_test.tyro';    Flag='--exit:3'; Code=0; Golden='roadmap02_p1_restart_count.txt'; Pattern='2' },
    @{ Script='tests\roadmap02_p1_helpers_test.tyro';    Flag='--exit';  Code=0; Golden='roadmap02_p1_helpers_out.txt';  Pattern='ALL P1-4 HELPER CHECKS PASSED' },
    @{ Script='tests\roadmap02_p2_error_labels_test.tyro'; Flag='--exit:2'; Code=1; Stdout='timer #1:' },
    @{ Script='tests\roadmap02_p3_sound_generate_test.tyro'; Flag='--exit'; Code=0; Stdout='sound.generate: true' },
    @{ Script='tests\roadmap02_p3_console_read_test.tyro'; Flag='--exit:2'; Code=0; Stdout='console.read returned: true' },
    @{ Script='tests\roadmap02_p3_pixelart_test.tyro'; Flag='--exit:2'; Code=0; Stdout='pixelart engine checks passed' },
    @{ Script='tests\roadmap02_p3_scores_test.tyro'; Flag='--exit'; Code=0; Stdout='score engine checks passed' },
    @{ Script='tests\score_table_test.tyro'; Flag='--exit'; Code=0; Stdout='ALL SCORE TABLE CHECKS PASSED' },
    @{ Script='tests\roadmap02_p3_state_test.tyro'; Flag='--exit'; Code=0; Stdout='state engine checks passed' },
    # Phase 0 engine features for the Road Fighter port: canvas.clip (E1),
    # sheet.image (E4) and music.play(file, loop) (E8).
    @{ Script='tests\clip.tyro'; Flag='--exit:5'; Code=0; Golden='clip_out.txt'; Pattern='failures=0' },
    # canvas.origin(x, y) / canvas.origin(): the split-screen companion to
    # clip(), added for the Road Fighter 2-player viewport. Same Lua-writes /
    # Python-reads split as clip, since images.save() is queued.
    @{ Script='tests\origin.tyro'; Flag='--exit:5'; Code=0; Golden='origin_out.txt'; Pattern='failures=0' },
    @{ Script='tests\sheet_image.tyro'; Flag='--exit:5'; Code=0; Golden='sheet_image_out.txt'; Pattern='failures=0' },
    @{ Script='tests\music_loop.tyro'; Flag='--exit:5'; Code=0; Golden='music_loop_out.txt'; Pattern='failures=0' },
    # sound.loopFile(file [, volume]): a gapless file loop - the same voice as
    # loopPlay, fed by decoded samples instead of a generated waveform. Added
    # for the Road Fighter engine sample (sound/car_running.ogg).
    @{ Script='tests\loop_file.tyro'; Flag='--exit:5'; Code=0; Golden='loop_file_out.txt'; Pattern='failures=0' },
    # The loop voice list: sound.loopAdd()/loopAddWave()/loopFile()/loopPlay()
    # append independent voices and report a stable handle, and
    # loopStop(handle)/loopPitch(handle, rate)/loopVolume(handle, vol) address
    # one voice, so a horn can run on top of the Road Fighter engine drone.
    @{ Script='tests\loop_list.tyro'; Flag='--exit:6'; Code=0; Golden='loop_list_out.txt'; Pattern='failures=0' },
    # Translucent canvas drawing composites correctly (the blend-mode fix).
    # The Lua half saves the PNG; temp\verify_canvas_alpha.py reads it back.
    @{ Script='tests\canvas_alpha.tyro'; Flag='--exit:5'; Code=0; Golden='canvas_alpha_out.txt'; Pattern='failures=0' },
    # --modulepath=<dir>: the extra require() root, and the proof that the
    # sandbox still holds without it (same script, run twice).
    @{ Script='tests\modulepath.tyro'; Flag='--exit'; Code=0; Extra='--modulepath=tests\modulepath_lib'; Golden='modulepath_out.txt'; Pattern='failures=0' },
    @{ Script='tests\modulepath.tyro'; Flag='--exit'; Code=0; Extra='absent'; Golden='modulepath_absent_out.txt'; Pattern='failures=0' },
    # images.pixels(): raw RGBA readback, which an asset baker needs to pull a
    # collision mask out of the sheet it sits beside.
    @{ Script='tests\images_pixels.tyro'; Flag='--exit'; Code=0; Golden='images_pixels_out.txt'; Pattern='all checks passed' }
)
$failed = 0
Remove-Item 'tests\roadmap02_p1_restart_count.txt',
  'tests\roadmap02_p3_scores_probe.txt',
  'tests\score_table_board.txt', 'tests\score_table_best.hi' -ErrorAction SilentlyContinue
Remove-Item 'tests\roadmap02_p3_pixelart_probe.png',
  'tests\roadmap02_p3_atlas_probe.sprite' -ErrorAction SilentlyContinue
# Phase 0 goldens: remove first so a script that stops early cannot pass on a
# stale file left by a previous run.
Remove-Item 'tests\clip_out.txt', 'tests\clip_sheet.png',
  'tests\origin_out.txt', 'tests\origin_sheet.png',
  'tests\sheet_image_out.txt', 'tests\sheet_image_src.png',
  'tests\sheet_image_atlas.sprite', 'tests\music_loop_out.txt',
  'tests\music_loop_probe.wav', 'tests\loop_file_out.txt',
  'tests\loop_file_probe.wav', 'tests\loop_list_out.txt',
  'tests\loop_list_probe.wav', 'tests\canvas_alpha_out.txt',
  'tests\canvas_alpha.png',
  'tests\modulepath_out.txt', 'tests\modulepath_absent_out.txt',
  'tests\images_pixels_out.txt' -ErrorAction SilentlyContinue
foreach ($c in $cases) {
    $extra = $c.Extra
    if ($extra) {
        $text = (& $exe $c.Script $c.Flag $extra 2>&1 | Out-String)
    } else {
        $text = (& $exe $c.Script $c.Flag 2>&1 | Out-String)
    }
    $code = $LASTEXITCODE
    $ok = ($code -eq $c.Code)
    if ($ok -and $c.Golden) {
        $golden = Join-Path 'tests' $c.Golden
        $ok = (Test-Path $golden) -and ((Get-Content $golden -Raw) -match [regex]::Escape($c.Pattern))
    }
    if ($ok -and $c.Stdout) {
        $ok = ($text -match [regex]::Escape($c.Stdout))
    }
    if ($ok) { $mark = 'PASS' } else { $mark = 'FAIL'; $failed++ }
    "$mark $($c.Script) exit=$code expected=$($c.Code)"
}
# Packaging: --export must produce a runnable folder with a generated fuse.conf.
Remove-Item 'tests\temp_export' -Recurse -Force -ErrorAction SilentlyContinue
& $exe 'games\bubblepop\bubblepop.tyro' '--export=tests\temp_export' '--set-title=Export Probe' 2>&1 | Out-Null
$conf = 'tests\temp_export\fuse.conf'
if ((Test-Path $conf) -and ((Get-Content $conf -Raw) -match 'title=Export Probe')) {
    'PASS --export folder + --set-title'
} else {
    'FAIL --export folder + --set-title'
    $failed++
}
Remove-Item 'tests\temp_export' -Recurse -Force -ErrorAction SilentlyContinue

# Road Fighter's skid sound (car_brake.ogg on a spin). It runs from the game's
# own folder, because the game loads img/ sound/ and maps/ relative to the
# process folder rather than the script, so it cannot go in $cases above.
# The golden is written next to the script.
Remove-Item 'tests\roadfighter_skid_out.txt' -ErrorAction SilentlyContinue
Push-Location 'games\roadfighter'
& '..\..\bin\tyro.exe' '..\..\tests\roadfighter_skid_test.tyro' '--modulepath=.' '--console' '--exit:20' 2>&1 | Out-Null
$skidCode = $LASTEXITCODE
Pop-Location
$skidOut = 'tests\roadfighter_skid_out.txt'
$skidOk = ($skidCode -eq 0) -and (Test-Path $skidOut) -and
          ((Get-Content $skidOut -Raw) -match 'fails=0')
if ($skidOk) {
    'PASS tests\roadfighter_skid_test.tyro exit=0 expected=0'
} else {
    'FAIL tests\roadfighter_skid_test.tyro exit=' + $skidCode + ' expected=0'
    $failed++
}
Remove-Item $skidOut -ErrorAction SilentlyContinue

"BANNER screenshot: bin\tyro.exe tests\roadmap02_p0_banner_test.tyro --exit:2 --screenshot:1"
if ($failed -gt 0) { exit 1 }
'ALL ROADMAP02 SMOKE CHECKS PASSED'
