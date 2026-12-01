-- Finder hands documents to an application as Apple events, not as
-- arguments, so this wrapper passes them on to fed.
on open theFiles
	repeat with f in theFiles
		do shell script "@FED@ --gui " & quoted form of POSIX path of f
	end repeat
end open

on run
	do shell script "@FED@ --gui"
end run
