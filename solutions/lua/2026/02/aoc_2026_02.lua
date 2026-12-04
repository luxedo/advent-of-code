--[[
ElfScript Brigade

Advent Of Code 2026 Day 02
Lua Solution

Day 2: Fulminating Farmland

https://adventofcode.com/2026/day/2
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

local function solve_pt1(input_data, args)
	local path = "r" .. input_data
	return WalkPath(path)
end

local function solve_pt2(input_data, args)
	local path = SortPath("r" .. input_data, "rvbgyo")
	return WalkPath(path)
end

function WalkPath(path)
	local waypoints = GenerateWaypoints("roygbv")
	local acc = 0
	for i = 1, #path - 1 do
		acc = acc + waypoints[path:sub(i, i + 1)]
	end
	return acc
end

function SortPath(input, order)
	local function toTable(s)
		local t = {}
		s:gsub(".", function(c)
			table.insert(t, c)
			return c
		end)
		return t
	end
	local priorityList = toTable(order)
  local priority = {}
  for key, value in pairs(priorityList) do
    priority[value] = key
  end
	local t = toTable(input)
	table.sort(t, function(a, b)
		return priority[a] < priority[b]
	end)
	return table.concat(t)
end

function GenerateWaypoints(input)
	local waypoints = {}
	for i = 1, #input do
		for j = 1, #input do
			local gap = j - i
			if gap <= 0 then
				gap = #input + gap
			end
			waypoints[input:sub(i, i) .. input:sub(j, j)] = gap
		end
	end
	return waypoints
end

function PrettyPrint(table)
	local s = "{\n"
	for key, value in pairs(table) do
		s = s .. string.format("  %s: %s,\n", key, value)
	end
	s = s .. "}"
	return s
end

fireplace.v1_run(solve_pt1, solve_pt2)
