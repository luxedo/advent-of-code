--[[
ElfScript Brigade

Advent Of Code 2026 Day 11
Lua Solution

Day 11: Sprawling Warehouse

https://adventofcode.com/2026/day/11
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

Register = {}
Register.__index = Register

Instructions = {}
Instructions.__index = Instructions

Instruction = {}
Instruction.__index = Instruction

function Instructions.parse(input)
	local self = {}
	for row in string.gmatch(input, "[^\n]+") do
		table.insert(self, Instruction.parse(row))
	end

	return setmetatable(self, Instructions)
end

function Instruction.parse(input)
	local expr, cond = string.match(input, "^acc = (.-) if (.*)$")
	if not expr then
		expr = string.match(input, "^acc = (.-)$")
	end
	return setmetatable({
		expr = Instruction.parse_expr(expr),
		cond = Instruction.parse_cond(cond),
	}, Instruction)
end

function Instruction:apply(acc)
	local n = self.expr.value
	if self.expr.kind == "add" then
		return acc + n
	elseif self.expr.kind == "sub" then
		return acc - n
	elseif self.expr.kind == "rsub" then
		return n - acc
	end
end

function Instruction:apply_rev(acc)
	local n = self.expr.value
	if self.expr.kind == "add" then
		return acc - n
	elseif self.expr.kind == "sub" then
		return acc + n
	elseif self.expr.kind == "rsub" then
		return n - acc
	end
end

function Instruction:apply_rev_interval(iv)
	local r_low = self:apply_rev(iv.low)
	local r_high = self:apply_rev(iv.high)
	if r_low > r_high then
		r_low, r_high = r_high, r_low
	end
	return { low = r_low, high = r_high }
end

function Instruction:check_cond(acc)
	if self.cond == nil then
		return true
	end
	if self.cond.op == ">" then
		return acc > self.cond.value
	else
		return acc < self.cond.value
	end
end

function Instruction:check_cond_rev(acc)
	if self.cond == nil then
		return true
	end
	if self.cond.op == ">" then
		return acc <= self.cond.value
	else
		return acc >= self.cond.value
	end
end

function Instruction:filter_interval(iv, use_cond)
	if iv == nil or iv.low > iv.high then
		return nil
	end
	if self.cond == nil then
		-- No condition: true branch is always valid; false branch (skipping) is impossible
		if use_cond then
			return { low = iv.low, high = iv.high }
		else
			return nil
		end
	end

	local low, high = iv.low, iv.high
	local v = self.cond.value
	local op = self.cond.op

	if use_cond then
		-- Want x where cond(x) is true:
		--   op == ">" : x > v  => x >= v + 1
		--   op == "<" : x < v  => x <= v - 1
		if op == ">" then
			if low <= v then
				low = v + 1
			end
		else
			if high >= v then
				high = v - 1
			end
		end
	else
		-- Want x where cond(x) is false:
		--   op == ">" : not (x > v) => x <= v
		--   op == "<" : not (x < v) => x >= v
		if op == ">" then
			if high > v then
				high = v
			end
		else
			if low < v then
				low = v
			end
		end
	end

	if low > high then
		return nil
	end
	return { low = low, high = high }
end

function Instructions:apply(acc)
	for _, instructon in ipairs(self) do
		if instructon:check_cond(acc) then
			acc = instructon:apply(acc)
		end
	end
	return acc
end

function Instructions:trace_back(acc)
	local accs = { { low = acc, high = acc } }

	for i = #self, 1, -1 do
		local instruction = self[i]
		local new_accs = {}

		for i, iv in ipairs(accs) do
			if instruction.cond == nil then
				local cur = instruction:apply_rev_interval(iv)
				if cur and cur.low <= cur.high then
					table.insert(new_accs, cur)
				end
			else
				local from_taken = instruction:filter_interval(instruction:apply_rev_interval(iv), true)
				if from_taken then
					table.insert(new_accs, from_taken)
				end
				local from_skipped = instruction:filter_interval(iv, false)
				if from_skipped then
					table.insert(new_accs, from_skipped)
				end
			end
		end

		accs = Instructions.merge_intervals(new_accs)
	end

	return accs
end

function Instructions.merge_intervals(intervals)
	if #intervals <= 1 then
		return intervals
	end

	table.sort(intervals, function(a, b)
		if a.low == b.low then
			return a.high < b.high
		end
		return a.low < b.low
	end)

	local merged = { { low = intervals[1].low, high = intervals[1].high } }
	for i = 2, #intervals do
		local cur = intervals[i]
		local last = merged[#merged]
		if cur.low <= last.high + 1 then
			if cur.high > last.high then
				last.high = cur.high
			end
		else
			table.insert(merged, { low = cur.low, high = cur.high })
		end
	end

	return merged
end

function Instruction.parse_expr(expr)
	local sign, number = string.match(expr, "^acc ([+-]) (-?[0-9]+)$")
	if sign == "+" then
		local value = tonumber(number)
		return {
			kind = "add",
			value = value,
		}
	elseif sign == "-" then
		local value = tonumber(number)
		return {
			kind = "sub",
			value = value,
		}
	else
		number = string.match(expr, "^(-?[0-9]+) [-] acc$")
		local value = tonumber(number)
		return {
			kind = "rsub",
			value = value,
		}
	end
end

function Instruction.parse_cond(cond)
	if cond == nil then
		return nil
	end
	local op, number = string.match(cond, "^acc ([><]) (-?[0-9]+)$")
	local value = tonumber(number)
	return {
		op = op,
		value = value,
	}
end

local function solve_pt1(input_data, args)
	local instructions = Instructions.parse(input_data)
	local location_id = 2026
	return instructions:apply(location_id)
end

local function solve_pt2(input_data, args)
	local instructions = Instructions.parse(input_data)
	local item_number = 2026
	local count = 0
	for _, iv in ipairs(instructions:trace_back(item_number)) do
		count = count + (iv.high - iv.low + 1)
	end
	return count
end

fireplace.v1_run(solve_pt1, solve_pt2)

--[[

{2026}

acc = acc + -359 => acc = acc + 359
{2385}

acc = 4769 - acc if acc < 2385 => -acc = acc - 4769 => acc = -acc + 4769
{2384, 2385}

acc = acc + -1 if acc < 2384 => acc + 1
{2384, 2385}

acc = 4765 - acc if acc < 2382
{2381, 2382}

acc = acc + 1 if acc > 2380
{2380, 2381}

]]
