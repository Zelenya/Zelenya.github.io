#!/usr/bin/env roc
# Requires Roc, ffmpeg, ffprobe and cwebp
# Run from the repo root with the animated PNG exports in illustrations/
# roc scripts/Pics.roc -- illustrations
# Append comic to preview a filled comic strip
# Review the WebP strips and CSS in generated/ before copying them into the site
app [main!] {
	pf: platform "https://github.com/niclas-ahden/basic-cli/releases/download/0.24.0/2mx1EsQx1HEG7HdbW2CwUpexvmJZW4nSCpjbur5GXyRe.tar.zst",
}
import pf.Cmd
import pf.Path
import pf.Stdout
import pf.Stderr
import pf.OsStr

# Holds are milliseconds per frame and returns reuse a zero-based frame for a given duration
Clip : { id : Str, holds : List(U64), returns : List((U64, U64)) }

filled = ["care", "house", "water", "game", "draw", "course", "movies", "book", "pics"]

clips : List(Clip)
clips = [
	{ id: "care", holds: [85, 145, 145, 300, 100, 395], returns: [] },
	{ id: "house", holds: [75, 140, 160, 150, 140, 135, 150], returns: [] },
	{ id: "water", holds: [85, 85, 75, 125, 210, 455, 140, 105], returns: [] },
	{ id: "game", holds: [85, 75, 70, 65, 180, 75, 500], returns: [] },
	{ id: "draw", holds: [70, 130, 95, 95, 105, 100, 105, 100, 325], returns: [] },
	{ id: "course", holds: [70, 115, 160, 245, 165, 110, 115], returns: [] },
	{ id: "movies", holds: [75, 110, 145, 120, 155, 170, 115, 155], returns: [] },
	{ id: "comic", holds: [75, 100, 195, 115, 150, 150, 460, 105, 150], returns: [] },
	{ id: "book", holds: [80, 115, 150, 375, 160, 120], returns: [] },
	{ id: "pics", holds: [65, 70, 65, 60, 65, 80, 290], returns: [(4, 80), (1, 105)] },
]

fail! = |code, message| {
	Stderr.line!(message)?
	Err(Exit(code))
}

main! = |args| {
	match args.map(OsStr.display) {
		[_, source, .. as colored] => generate!(source, colored)
		_ => fail!(2, "Usage: roc scripts/Pics.roc -- EXPORTS [comic ...]")
	}
}

generate! = |source, colored| {
	ids = clips.map(|clip| clip.id)
	for id in colored {
		if !ids.contains(id) {
			return fail!(2, "Unknown drawing '${id}'. Choose from ${Str.join_with(ids, ", ")}.")
		}
	}
	# Check the 256 × 256 exports before writing any strips
	for clip in clips {
		path = "${source}/${clip.id}.png"
		probe = Cmd.new_str("ffprobe")
			.args_str(["-v", "error", "-count_frames", "-select_streams", "v:0"])
			.args_str(["-show_entries", "stream=width,height,nb_read_frames", "-of", "csv=p=0", path])
		actual = match probe.exec_output!() {
			Ok(out) => out.stdout_utf8.trim()
			Err(NonZeroExitCode(out)) => return fail!(1, "Cannot decode ${path}. ${out.stderr_utf8_lossy}")
			Err(_) => return fail!(1, "Cannot run ffprobe. Install FFmpeg first.")
		}
		expected = "256,256,${clip.holds.len().to_str()}"
		if actual != expected {
			return fail!(1, "${path} expected width,height,frames ${expected}. Found ${actual}. Check the export and timing list.")
		}
	}
	Path.utf8("generated/img/pics").create_all!()?
	Path.utf8("generated/css").create_all!()?
	# Premultiply before resizing to keep translucent edges clean
	resize = "format=gbrap16le,premultiply=inplace=1,scale=128:-1:flags=area,unpremultiply=inplace=1,format=rgba"
	for clip in clips {
		strip = "generated/${clip.id}.strip.png"
		output = "generated/img/pics/${clip.id}.webp"
		count = clip.holds.len().to_str()
		resize_cmd = Cmd.new_str("ffmpeg")
			.args_str(["-nostdin", "-v", "error", "-xerror", "-y"])
			.args_str(["-f", "apng", "-ignore_loop", "1", "-i", "${source}/${clip.id}.png"])
			.args_str(["-vf", "${resize},tile=1x${count}", "-frames:v", "1", "-update", "1", strip])
		resize_cmd.exec_cmd!() ?? return fail!(1, "FFmpeg failed on ${clip.id}.png. Check that FFmpeg is installed.")
		encode_cmd = Cmd.new_str("cwebp")
			.args_str(["-quiet", "-lossless", "-exact", "-m", "6", strip, "-o", output])
		encode_cmd.exec_cmd!() ?? return fail!(1, "Cannot encode ${output}. Check that cwebp is installed.")
		Path.utf8(strip).delete!()?
		Stdout.line!("${output} • frames: ${count}")?
	}
	# Turn frame timings into CSS keyframes for each strip
	colors = filled.concat(colored)
	blocks = clips.map(|clip| animation(clip, colors.contains(clip.id)))
	header = "/* The first pose is also the resting pose. Hold each drawing until the next stop */\n"
	Path.utf8("generated/css/pics.css").write_utf8!(header.concat(Str.join_with(blocks, "\n\n")).concat("\n"))
}

animation : Clip, Bool -> Str
animation = |clip, color| {
	id = clip.id
	count = clip.holds.len()
	beats = clip.holds.map_with_index(|ms, i| (i, ms)).concat(clip.returns)
	duration = beats.fold(0, |total, (_, ms)| total + ms)
	prop = if color "background" else "mask"
	size = "100% ${(100 * count).to_str()}%"
	style = if color "mask-image: none; background: var(--strip) 50% 0 / ${size} no-repeat;" else "mask-size: ${size};"
	reset = if color "#${id} .drawing { filter: none; }\n" else ""
	var $elapsed = 0
	var $css = "${reset}#${id} .drawing::before { --play: sketch-${id} ${duration.to_str()}ms steps(1, end); ${style} }\n@keyframes sketch-${id} {\n"
	for (index, ms) in beats {
		$css = $css.concat("  ${percent($elapsed, duration)} { ${prop}-position: 50% ${percent(index, count - 1)}; }\n")
		$elapsed = $elapsed + ms
	}
	$css.concat("  100% { ${prop}-position: 50% 0%; }\n}")
}

percent : U64, U64 -> Str
percent = |part, whole| {
	thousandths = (part * 100000 + whole // 2) // whole
	value = thousandths.to_dec() / 1000
	"${value.to_str().drop_suffix(".0")}%"
}

expect percent(85, 1280) == "6.641%"
expect percent(1, 6) == "16.667%"
expect percent(1, 8) == "12.5%"
expect percent(1, 64) == "1.563%"
expect percent(0, 5) == "0%"
