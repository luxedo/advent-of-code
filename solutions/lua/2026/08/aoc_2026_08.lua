--[[
ElfScript Brigade

Advent Of Code 2026 Day 08
Lua Solution

Day 8: Word Pass

https://adventofcode.com/2026/day/8
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

Password = {}
Password.__index = Password

Layer = {}
Layer.__index = Layer

Layers = {}
Layers.__index = Layers

function Password.parse(input)
	local seed, start, length =
		string.match(input, "Seed: ([a-z]+)\nPassword start: ([0-9]+)\nPassword length: ([0-9]+)")
	start, length = tonumber(start), tonumber(length)
	return setmetatable({
		step = 0,
		seed = seed,
		start = start,
		end_idx = start + length - 1,
		length = length,
	}, Password)
end

function Password:set_start(value)
	self.start = value
	self.end_idx = value + self.length - 1
end

function Password:expand()
	if #self.seed >= self.end_idx then
		return string.sub(self.seed, self.start, self.end_idx)
	end
	self.step = self.step + 1
	local append = string.sub(self.seed, self.step, (2 * self.step - 1))
	self.seed = self.seed .. string.reverse(append)
	return self:expand()
end

function Layer.new(start_idx, end_idx, step)
	return setmetatable({
		start_idx = start_idx,
		end_idx = end_idx,
		step = step,
		ref_end = (2 * step) - 1,
	}, Layer)
end

function Layer:prev_idx(idx)
	local offset = idx - self.start_idx
	return self.ref_end - offset
end

function Layers.new(seed)
	return setmetatable({
		seed = seed,
	}, Layers)
end

function Layers:search(idx)
	local n = math.ceil((1 + math.sqrt(1 + 8 * (idx - #self.seed))) / 2)
	local step = n - 1
	local start_idx = #self.seed + (step * (step - 1)) / 2 + 1
	local end_idx = #self.seed + (n * (n - 1)) / 2
	return Layer.new(start_idx, end_idx, step)
end

function Layers:trace_back(idx)
	if idx <= #self.seed then
		return string.sub(self.seed, idx, idx)
	end
	local layer = self:search(idx)
	local prev_idx = layer:prev_idx(idx)
	return self:trace_back(prev_idx)
end

local function solve_pt1(input_data, args)
	local password = Password.parse(input_data)
	return password:expand()
end

local function solve_pt2(input_data, args)
	local password = Password.parse(input_data)
	password:set_start(password.start + 100000000000000)
	local layers = Layers.new(password.seed)
	local ans = ""
	for i = 0, password.length - 1 do
		local c = layers:trace_back(password.start + i)
		ans = ans .. c
	end
	return ans
end

fireplace.v1_run(solve_pt1, solve_pt2)
