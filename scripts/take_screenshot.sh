#!/bin/sh

scrot -z -e 'xclip -selection clipboard -t image/png -i $f'
