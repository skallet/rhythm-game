.PHONY: prepare run build clean help

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-15s\033[0m %s\n", $$1, $$2}'

prepare: ## Copy .env.example to .env and install dependencies
	cp -n .env.example .env || true
	npm install

run: ## Start dev server with hot reload on port 3000
	npx shadow-cljs watch app

build: ## Build optimized production JS bundle
	npx shadow-cljs release app

clean: ## Remove build artifacts
	rm -rf public/js .shadow-cljs node_modules
