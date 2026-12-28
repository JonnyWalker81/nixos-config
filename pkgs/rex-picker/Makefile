.PHONY: build test
build:
	CGO_ENABLED=0 go build -o bin/ .

# test/run.sh needs the rex and jq commands, and starts isolated Rex servers.
test: build
	gofmt -l . | (! grep .)
	go vet ./...
	go test ./...
	test/run.sh
