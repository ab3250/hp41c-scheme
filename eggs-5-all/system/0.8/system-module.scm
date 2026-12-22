;;;; system-module.scm

(import scheme)
(module system ((define-system make-component)
		<system>
		system-name
		system-components
		current-system
		<component>
		component-name
		<file>
		file-dependencies
		file-includes
		<scheme-file>
		<compiled-scheme-file>
		find-component
		file
		scheme-file
		compiled-scheme-file
		file-path
		load-system
		compile-system
		clean-system
		build-system
		file-needs-reload?
		file-needs-recompile?
		file-needs-rebuild?
		clean-file
		build-file
		reload-file
		rebuild-file
		recompile-file)

"system.scm")
