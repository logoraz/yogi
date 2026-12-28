# Thumbnailer

A core extension that puts a picture in a copy of a video as its cover.
The original is never touched; the copy is written beside it as
`NAME-thumb.TYPE` (`-thumb-2` and so on when that is taken).

It is on by default. To switch it off, put this in `config.lisp`:

```lisp
(use-extension :thumbnailer :enabled nil)
```

In a dired listing, press `T` on a video and type the path of a picture;
the other pane's directory is written for you to start from. Or mark a
video and a picture and press `T`, and nothing is asked. The copy is made
in the background and shows as arrived. It needs `ffmpeg` and `ffprobe`
on the path.

## What holds a cover

| Container          | Cover kept as                   | Copy        |
| ------------------ | ------------------------------- | ----------- |
| mp4, m4v, mov      | picture stream, `attached_pic`  | same type   |
| mkv, mka           | attachment, `cover.jpg`/`.png`  | same type   |
| webm, mpeg, avi... | cannot hold one                 | mkv         |

The streams are copied, not encoded again. A cover the video has already
is left out of the copy. Pictures other than JPEG and PNG are made a JPEG
first.
