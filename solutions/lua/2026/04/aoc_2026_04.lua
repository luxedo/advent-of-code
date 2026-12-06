--[[
ElfScript Brigade

Advent Of Code 2026 Day 04
Lua Solution

Day 4: Perilous Pier

https://adventofcode.com/2026/day/4
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

BarCodes = {}
BarCodes.__index = BarCodes

BarCode = {}
BarCode.__index = BarCode

function BarCodes.new(input)
	local barCodes = {}
	for code in string.gmatch(input, "[^\n]+") do
		table.insert(barCodes, BarCode.new(code))
	end
	return setmetatable(barCodes, BarCodes)
end

function BarCodes:countInstructions()
	local acc = 0
	for _, code in pairs(self) do
		acc = acc + #code:minInstructions()
	end
	return acc
end

function BarCode.new(code)
	local row = {}
	for i = 1, #code do
		table.insert(row, code:sub(i, i))
	end
	return BarCode.fromTable(row)
end

function BarCode.fromTable(row)
	return setmetatable(row, BarCode)
end

function BarCode:minInstructions()
	if #self == 0 then
		return ""
	end

	for size = 1, #self do
		local guess = table.concat(self, "", 1, size)
		local match = self:reduceGuess(guess)
		if match ~= nil then
			return match
		end
	end
end

function BarCode:reduceGuess(guess)
	if #self == 0 then
		return guess
	end
	for i = 1, math.min(#guess, #self) do
		local g = guess:sub(i, i)
		local s = self[i]

		if s ~= "?" then
			if g ~= "?" and s ~= g then
				return nil
			end
			guess = guess:sub(1, i - 1) .. s .. guess:sub(i + 1)
		end
	end

	local newCode = BarCode.fromTable({ table.unpack(self, #guess + 1) })
	return newCode:reduceGuess(guess)
end

local function solve_pt1(input_data, args)
	local barCodes = BarCodes.new(input_data)
	return barCodes:countInstructions()
end

local function solve_pt2(input_data, args)
	local barCode = BarCode.new(input_data:gsub("\n", ""))
	return #barCode:minInstructions()
end

fireplace.v1_run(solve_pt1, solve_pt2)
