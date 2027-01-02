# frozen_string_literal: true

require "fileutils"

def writeFileSync(path, content)
  FileUtils.mkdir_p(File.dirname(path))
  File.write(path, content, encoding: "UTF-8")
end

def readFileSync(path)
  File.read(path, encoding: "UTF-8")
end

def loopE(n, action)
  i = 0
  while i < n
    action.call
    i += 1
  end
end
