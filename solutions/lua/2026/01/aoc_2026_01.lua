--[[
ElfScript Brigade

Advent Of Code 2026 Day 01
Lua Solution

Day 1: Dusty Shed

https://adventofcode.com/2026/day/1
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

local function solve_pt1(input_data)
	local t = {}
	for line in Split(input_data) do
		local v = t[line] or 0
		t[line] = v + 1
	end

	local acc = 1
	for _, common in pairs(MostCommon(t, 3)) do
		acc = acc * common
	end
	return acc
end

local function solve_pt2(input_data)
	local t = {}
	for line in Split(input_data) do
		local v = t[line] or 0
		t[line] = v + 1
	end

	local acc = 1
	for _, common in pairs(LeastCommon(t, 3)) do
		acc = acc * common
	end
	return acc
end

function Split(s)
  return s:gmatch("([^\n]*)\n?")
end

function SortByValue(counts)
	local sorted = {}
	for p in pairs(counts) do
		table.insert(sorted, p)
	end

	table.sort(sorted, function(a, b)
		return counts[a] > counts[b]
	end)
	return sorted
end

function MostCommon(counts, k)
	local sorted = SortByValue(counts)
	local limit = math.min(k, #sorted)
	local result = {}
	for i = 1, limit do
		result[i] = sorted[i]
	end

	return result
end

function LeastCommon(counts, k)
	local sorted = SortByValue(counts)
	local startIdx = math.max(1, #sorted - k + 1)
	local result = {}
	for i = startIdx, #sorted do
		result[i] = sorted[i]
	end

	return result
end


fireplace.v1_run(solve_pt1, solve_pt2)
