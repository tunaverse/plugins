# syntax-highlighting

Colours the text of buffers. A language registers a highlighter for its major mode or its language: a worker of `jobs`, the layers it fills and the input it needs. Each buffer with a highlighter has a job that follows its edits and sets the spans that changed, so no highlighting runs on the main thread. A highlighter can mark ranges of its buffer as another language; that language's highlighter colours each range in a job of its own, and its faces replace the host's there. The job's loop is the plain library `(syntax-highlighting job)`.
