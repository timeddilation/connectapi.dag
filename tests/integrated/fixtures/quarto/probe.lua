function Pandoc(doc)
  local seconds = tonumber(os.getenv("PROBE_SLEEP_SECONDS") or "0")
  if seconds > 0 then
    print("probe: sleeping " .. seconds .. " seconds")
    os.execute("sleep " .. seconds)
  end
  if os.getenv("PROBE_FAIL") == "1" then
    -- Quarto logs error() from a filter and carries on, so exit instead.
    io.stderr:write("probe: failing on purpose\n")
    os.exit(1)
  end
  print("probe: rendered")
  return doc
end
