--[[
ElfScript Brigade

Advent Of Code 2026 Day 05
Lua Solution

Day 5: Rhythmic Factory

https://adventofcode.com/2026/day/5
]]

package.path = "/home/john/code/fireplace/esb_fireplace-lua/src/?.lua;" .. package.path
local fireplace = require("fireplace")

-- 🎅🎄❄️☃️🎁🦌
-- Bright Christmas lights HERE

Buttons = {}
Buttons.__index = Buttons

Button = {}
Button.__index = Button

Display = {}
Display.__index = Display

function Buttons.new(input)
	local self = {}
	for button in string.gmatch(input, "[[]([^]]+)[]]") do
		table.insert(self, Buttons.parseButton(button))
	end
	return setmetatable(self, Buttons)
end

function Buttons.parseButton(button)
	if button == "oct" then
		return {
			kind = "oct",
			value = button,
			apply = Button.oct(),
		}
	end
	if button == "bksp" then
		return {
			kind = "bksp",
			value = button,
			apply = Button.bksp(),
		}
	end
	local div = button:match("/([0-9]+)")
	if div then
		return {
			kind = "div",
			value = button,
			apply = Button.div(tonumber(div)),
		}
	end
	local mul = button:match("*([0-9]+)")
	if mul then
		return {
			kind = "mul",
			value = button,
			apply = Button.mul(tonumber(mul)),
		}
	end
	local m1, m2 = button:match("([0-9]+)->([0-9]+)")
	if m1 then
		return {
			kind = "map",
			value = button,
			apply = Button.map(tonumber(m1), tonumber(m2)),
		}
	end
	local num = button:match("([0-9]+)")
	if num then
		return {
			kind = "num",
			value = button,
			apply = Button.num(tonumber(num)),
		}
	end
	error("Cannot find button type")
end

function Button.oct()
	return function(s)
		s:set(string.format("%o", s:value()))
	end
end

function Button.bksp()
	return function(s)
		s:pop()
	end
end

function Button.div(n)
	return function(s)
		s:set(tostring(s:value() // n))
	end
end

function Button.mul(n)
	return function(s)
		s:set(tostring(s:value() * n))
	end
end

function Button.map(m1, m2)
	return function(s)
		if #s.stack == 0 then
			if m1 == 0 and m2 ~= 0 then
				s:push(m2)
			end
			return
		end

		for key, value in pairs(s.stack) do
			if value == tostring(m1) then
				s.stack[key] = m2
			end
		end
	end
end

function Button.num(n)
	return function(s)
		s:push(n)
	end
end

function Display.new()
	local self = {
		stack = {},
	}
	return setmetatable(self, Display)
end

function Display:press(button)
	button.apply(self)
end

function Display:pop()
	table.remove(self.stack)
end

function Display:push(n)
	if #self.stack == 0 and (n == 0 or n == "0") then
		return
	end
	if #self.stack == 4 then
		return
	end
	table.insert(self.stack, n)
end

function Display:value()
	if #self.stack == 0 then
		return 0
	end
	return tonumber(table.concat(self.stack))
end

function Display:set(n)
	self.stack = {}
	if n == "0" then
		return
	end
	if #n > 4 then
		return
	end
	for digit in string.gmatch(tostring(n), "%d") do
		table.insert(self.stack, digit)
	end
end

local function next_values(buttons, frontier, seen)
	local discovered = {}

	for start_val in pairs(frontier) do
		for _, button in ipairs(buttons) do
			local display = Display.new()
			display:set(tostring(start_val))
			display:press(button)
			local v = display:value()

			if not seen[v] then
				seen[v] = true
				discovered[v] = true
			end
		end
	end

	return discovered
end

local function start_pressing(buttons)
	local seen = {}
	local frontier = {}
	for _, button in ipairs(buttons) do
		local display = Display.new()
		display:press(button)
		local v = display:value()
		if not seen[v] then
			seen[v] = true
			frontier[v] = true
		end
	end
	return seen, frontier
end

local function solve_pt1(input_data, args)
	local buttons = Buttons.new(input_data)
	local seen, frontier = start_pressing(buttons)
	frontier = next_values(buttons, frontier, seen)
	frontier = next_values(buttons, frontier, seen)

	local acc = 0
	for v in pairs(seen) do
		acc = acc + v
	end

	return acc
end

local function solve_pt2(input_data, args)
	local buttons = Buttons.new(input_data)
	local seen, frontier = start_pressing(buttons)
	while next(frontier) ~= nil do
		frontier = next_values(buttons, frontier, seen)
	end

	local acc = 0
	for v in pairs(seen) do
		acc = acc + v
	end

	return acc
end

fireplace.v1_run(solve_pt1, solve_pt2)
