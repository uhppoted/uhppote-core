run:
	docker run --rm --ulimit nofile=20000:20000 -v "$PWD":/src -w /src golang go run main.go

run-no-reuse:
	docker run --rm --ulimit nofile=20000:20000 -v "$PWD":/src -w /src golang go run main.go -reuse=false
