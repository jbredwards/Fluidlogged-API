/*
 * Copyright (C) <2025 to Present> <jbredwards>
 *
 * All rights are reserved, except where explicitly granted by the original
 * copyright holder or where explicitly granted by the Mod Permissions License as
 * published by Jbredwards, either version 1 of the License, or (at your option)
 * any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT ANY
 * WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
 * PARTICULAR PURPOSE.
 *
 * See the Mod Permissions License for more details
 * <https://www.github.com/jbredwards/mod-permissions-license>.
 */

package git.jbredwards.fluidlogged_api.mod.common.fluid.util.impl;

import git.jbredwards.fluidlogged_api.api.util.FluidState;
import git.jbredwards.fluidlogged_api.mod.common.fluid.util.FluidCache;
import git.jbredwards.fluidlogged_api.mod.common.fluid.util.IFluidNeighborInfo;
import net.minecraft.block.state.IBlockState;
import net.minecraft.util.EnumFacing;
import net.minecraft.util.math.BlockPos;
import net.minecraft.world.IBlockAccess;

import javax.annotation.Nonnull;
import javax.annotation.Nullable;

/**
 *
 * @author jbred
 *
 */
public class FluidNeighborInfo implements IFluidNeighborInfo
{
    protected static final int MAX_READ_CACHE_CELLS = 4096;
    protected static final byte UNKNOWN = 0, FALSE = 1, TRUE = 2;

    @Nonnull public final FluidCache cache;
    @Nonnull public final FluidState originState;
    public final int originX, originY, originZ;

    @Nullable protected IBlockState[] blockStateReads;
    @Nullable protected IBlockState[] actualStateReads;
    @Nullable protected FluidState[] fluidStateReads;
    @Nullable protected byte[] canFluidFlowReads;
    protected int readCacheDepth, readCacheDiamX, readCacheDiamY, readCacheDiamZ, readCacheCells;
    protected boolean readCacheEnabled;

    public FluidNeighborInfo(@Nonnull final IBlockAccess accessIn, @Nonnull final BlockPos originIn, @Nonnull final FluidState originStateIn, final int radius) {
        if(accessIn instanceof FluidCache) {
            @Nonnull final FluidCache cacheIn = (FluidCache)accessIn;
            if(cacheIn.minX <= originIn.getX() - radius
            && cacheIn.maxX >= originIn.getX() + radius
            && cacheIn.minY <= originIn.getY() - 1
            && cacheIn.maxY >= originIn.getY() + 1
            && cacheIn.minZ <= originIn.getZ() - radius
            && cacheIn.maxZ >= originIn.getZ() + radius) cache = cacheIn;
            else cache = new FluidCache(cacheIn.getWrapped(), originIn, radius, 1);
        }

        else cache = new FluidCache(accessIn, originIn, radius, 1);
        originState = originStateIn;
        originX = originIn.getX();
        originY = originIn.getY();
        originZ = originIn.getZ();
    }

    @Nonnull
    @Override
    public FluidCache getCache() { return cache; }

    @Nonnull
    @Override
    public FluidState getOrigin() { return originState; }

    @Override
    public int getOriginX() { return originX; }

    @Override
    public int getOriginY() { return originY; }

    @Override
    public int getOriginZ() { return originZ; }

    @Override
    public void beginReadCache() {
        if(readCacheDepth++ > 0) return;

        readCacheDiamX = cache.maxX - cache.minX + 1;
        readCacheDiamY = cache.maxY - cache.minY + 1;
        readCacheDiamZ = cache.maxZ - cache.minZ + 1;
        readCacheCells = readCacheDiamX * readCacheDiamY * readCacheDiamZ;
        readCacheEnabled = readCacheCells <= MAX_READ_CACHE_CELLS;
    }

    @Override
    public void endReadCache() {
        if(--readCacheDepth > 0) return;

        readCacheDepth = 0;
        readCacheEnabled = false;
        blockStateReads = null;
        actualStateReads = null;
        fluidStateReads = null;
        canFluidFlowReads = null;
    }

    protected int getReadCacheIndex(final int xi, final int yi, final int zi) {
        return readCacheEnabled && xi >= 0 && yi >= 0 && zi >= 0 && xi < readCacheDiamX && yi < readCacheDiamY && zi < readCacheDiamZ
                ? (yi * readCacheDiamZ + zi) * readCacheDiamX + xi
                : -1;
    }

    @Nonnull
    @Override
    public IBlockState getBlockStateI(final int xi, final int yi, final int zi) {
        final int index = getReadCacheIndex(xi, yi, zi);
        if(index < 0) return IFluidNeighborInfo.super.getBlockStateI(xi, yi, zi);

        @Nullable IBlockState[] reads = blockStateReads;
        if(reads == null) blockStateReads = reads = new IBlockState[readCacheCells];

        @Nullable IBlockState state = reads[index];
        if(state == null) reads[index] = state = IFluidNeighborInfo.super.getBlockStateI(xi, yi, zi);
        return state;
    }

    @Nonnull
    @Override
    public IBlockState getActualStateI(final int xi, final int yi, final int zi, @Nonnull final BlockPos pos, @Nonnull final IBlockState here) {
        final int index = getReadCacheIndex(xi, yi, zi);
        if(index < 0) return IFluidNeighborInfo.super.getActualStateI(xi, yi, zi, pos, here);

        @Nullable IBlockState[] reads = actualStateReads;
        if(reads == null) actualStateReads = reads = new IBlockState[readCacheCells];

        @Nullable IBlockState actualState = reads[index];
        if(actualState == null) reads[index] = actualState = IFluidNeighborInfo.super.getActualStateI(xi, yi, zi, pos, here);
        return actualState;
    }

    @Nonnull
    @Override
    public FluidState getFluidStateI(final int xi, final int yi, final int zi) {
        final int index = getReadCacheIndex(xi, yi, zi);
        if(index < 0) return IFluidNeighborInfo.super.getFluidStateI(xi, yi, zi);

        @Nullable FluidState[] reads = fluidStateReads;
        if(reads == null) fluidStateReads = reads = new FluidState[readCacheCells];

        @Nullable FluidState fluidState = reads[index];
        if(fluidState == null) reads[index] = fluidState = IFluidNeighborInfo.super.getFluidStateI(xi, yi, zi);
        return fluidState;
    }

    @Override
    public boolean canFluidFlowI(final int xi, final int yi, final int zi, @Nonnull final EnumFacing side) {
        final int index = getReadCacheIndex(xi, yi, zi);
        if(index < 0) return IFluidNeighborInfo.super.canFluidFlowI(xi, yi, zi, side);

        @Nullable byte[] reads = canFluidFlowReads;
        if(reads == null) canFluidFlowReads = reads = new byte[readCacheCells * EnumFacing.VALUES.length];

        final int slot = index * EnumFacing.VALUES.length + side.getIndex();
        if(reads[slot] == UNKNOWN) reads[slot] = IFluidNeighborInfo.super.canFluidFlowI(xi, yi, zi, side) ? TRUE : FALSE;
        return reads[slot] == TRUE;
    }
}
